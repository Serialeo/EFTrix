(* English physical labels and TeX from declarations, shared by stage reports.
   The renderer has no model/process-name dispatch and never evaluates an
   integral. Unsupported semantic objects fail rather than leaking program
   names into a report. *)
ClearAll[reportEscape,reportTextCell,reportTextTable,reportFramework,reportFrameworkNotation,
  reportKey,reportPresentation,reportDeclarations,
  reportInitialize,reportRegister,reportName,reportLocalName,reportTeX,
  reportFactors,reportProduct,reportSum,reportBoundary,reportFunction,reportHypergeometric,reportAppell,reportAffineScalar,
  reportMath,reportDisplay,reportHTMLTable,reportDocument,reportNavigation,reportSource,
  reportAbbreviate,reportBoundedTeX,reportPartFunctions,reportFunctionName,reportPartsHTML,
  reportConventions,reportFieldPresentation,reportField,reportFieldLegend,
  reportDomain,reportDifferential,reportVectorFactor,reportScalarProduct,reportLinkQ,reportCompanionDataFile];
(* Escaped text and tables of plain text cells. *)
reportEscape[x_] := StringReplace[ToString[x],
  {"&"->"&amp;","<"->"&lt;",">"->"&gt;","\""->"&quot;","'"->"&#39;"}];
reportTextCell[x_] := "<td>"<>reportEscape[x]<>"</td>";
reportTextTable[headers_List,rows_List] := "<table><thead><tr>"<>
  StringJoin[("<th>"<>reportEscape[#]<>"</th>")&/@headers]<>"</tr></thead><tbody>"<>
  StringJoin[("<tr>"<>StringJoin[reportTextCell/@#]<>"</tr>")&/@rows]<>"</tbody></table>";

(* Explicit report links may be relative paths or use an allowed URI scheme. *)
reportLinkQ[url_String] := Module[{trimmed=StringTrim[url],scheme},
  If[trimmed==="" || StringContainsQ[trimmed,RegularExpression["[\\x00-\\x1F\\x7F]"]],Return[False]];
  scheme=StringCases[trimmed,RegularExpression["(?i)^([a-z][a-z0-9+.-]*):"]->"$1"];
  scheme==={} || MemberQ[{"http","https","file"},ToLowerCase[FirstArgument[scheme]]]
];
reportLinkQ[_] := False;

reportCompanionDataFile[path_String] := With[{name=FileBaseName[path]<>".wxf"},
  If[FileType[FileNameJoin[{DirectoryName[path],name}]]===File,name,None]];
reportKey[x_] := With[{value=x},HoldComplete[value]];
reportPresentation[space_?(RecordQ["AlgebraSpace"])] := Lookup[algebraSpaceData[space],"Presentation",<||>];
reportPresentation[x_Association] := Lookup[If[StringQ[ExpressionForm[x]], Last[ExpressionArguments[x]], x],"Presentation",<||>];
reportDeclarations[problem_?(RecordQ["Calculation"])] := Module[
  {model=ObjectPart[problem, 2, "Model", 2],source=ObjectPart[problem, 2, "SourceContract", 2],
   spec=ObjectPart[problem, 2, "CalculationSpecification", 2],spaces,parameters,fields,result},
  spaces=Lookup[model,"AlgebraSpaces",{}];
  parameters=DeleteDuplicates@Cases[
    {Lookup[model,"Parameters",<||>],Lookup[spec,"Parameters",{}],
     Lookup[spec,"Regulators",{}],Lookup[spec,"OrderedLimits",{}],source},
    (_?(RecordQ["ScalarParameter"]))|(_?(RecordQ["ExternalVector"])),Infinity];
  fields=Map[<|"Field"->ObjectPart[#, 1],"Presentation"->reportPresentation[#]|>&,model["Fields"]];
  result=<|"Model"->Lookup[model,"Presentation",<||>],
    "Source"->Lookup[source,"Presentation",<||>],
    "Parameters"->parameters,
    "Symbols"->DeleteDuplicates@Flatten[Lookup[reportPresentation[#],"Symbols",{}]&/@spaces,1],
    "Fields"->fields,
    "Spaces"->Select[spaces,algebraSpaceKind[#]==="Bilinear"&]|>;
  result
];

(* A measurement declares further parameters, such as a detector position. *)
reportDeclarations[problem_?(RecordQ["Calculation"]),measurement_] := With[{declarations=reportDeclarations[problem]},
  Append[declarations,"Parameters"->DeleteDuplicates@Join[declarations["Parameters"],Cases[measurement,
    (KeyValuePattern[{"ParameterID"->_,"Declaration"->_Association}]?(RecordQ["ScalarParameter"]))|
    (KeyValuePattern[{"ExternalVector"->_,"VectorSpace"->_,"Declaration"->_Association}]?(RecordQ["ExternalVector"])),Infinity]]]];

reportRegister[expression_,p_Association] := Module[{key=reportKey[expression],previous},
  previous=Lookup[$reportNames,key,None];
  If[AssociationQ[previous] && previous["TeX"]=!=p["TeX"],
    Throw[Failure["ConflictingDeclaredNotation",<||>],reportTag]];
  AssociateTo[$reportNames,key->p]
];
reportInitialize[d_Association] := Module[{objects=d["Parameters"],p},
  $reportNames=<||>;$reportLocalNames=<||>;$reportLocalCounts=<||>;$reportUsed={};$reportFrameworkUsed={};
  Scan[reportRegister[#["Expression"],KeyDrop[#,"Expression"]]&,d["Symbols"]];
  $reportParameters=objects;
  Do[p=reportPresentation[obj];
    If[p=!=<||>,reportRegister[Which[ExpressionForm[obj]==="ScalarParameter",ObjectPart[obj, 2, "Expression"],ExpressionForm[obj]===Association,obj["Expression"],True,obj],p]],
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
reportMath[s_String] := "\\("<>reportEscape[s]<>"\\)";

(* Symbols the framework itself defines, declared once here. A report shows
   one through reportFramework, and its notation table lists those shown. *)
$reportFrameworkSymbols=<|
  "LoopOrder"-><|"TeX"->"\\ell","Name"->"Loop order of the bare contribution; its coupling powers are this order times the model's powers per loop"|>,
  "TimeOrdering"-><|"TeX"->"T,\\ \\bar T","Name"->"Time-ordered and anti-time-ordered branches; a cut separates them"|>,
  "ForwardGraphLoopNumber"-><|"TeX"->"L_F","Name"->"Loop number of the forward graph"|>,
  "BranchLoopNumbers"-><|"TeX"->"L_T,\\ L_{\\bar T}","Name"->"Loop numbers of the time-ordered and anti-time-ordered branches of a cut"|>,
  "SymmetryFactor"-><|"TeX"->"1/S","Name"->"Symmetry factor of the forward graph"|>,
  "Vertex"-><|"TeX"->"v_i","Name"->"Vertex i of the forward graph"|>,
  "Propagator"-><|"TeX"->"e_i","Name"->"Propagator i of the forward graph"|>,
  "ContributionClass"-><|"TeX"->"R^{r}V^{v}","Name"->"A cut with r real emissions and v virtual loops relative to the Born"|>,
  "Integral"-><|"TeX"->"I_k","Name"->"Integral k of the bare contribution, which is the sum of its integrals"|>,
  "Denominator"-><|"TeX"->"D_i","Name"->"Denominator i of an integral family"|>,
  "MasterFunction"-><|"TeX"->"M_n","Name"->"Master function n: the value of master integrals as a function of the kinematic invariants, declared once in Functions"|>,
  "SharedFunction"-><|"TeX"->"F_n","Name"->"Shared function n: arithmetic of the invariants that occurs repeatedly, named once and defined in Functions"|>,
  "ReportPart"-><|"TeX"->"\\mathcal E_n","Name"->"Abbreviated part n of a large expression; the parts table lists its terms and functions, the stage data hold it in full"|>
|>;
reportFramework[key_String] := (
  If[!MemberQ[$reportFrameworkUsed,key],AppendTo[$reportFrameworkUsed,key]];
  $reportFrameworkSymbols[key]["TeX"]);
reportFrameworkNotation[] := With[{keys=Select[Keys[$reportFrameworkSymbols],MemberQ[$reportFrameworkUsed,#]&]},
  If[keys==={},"",reportHTMLTable[{"Symbol","Meaning"},
    {reportMath[$reportFrameworkSymbols[#]["TeX"]],reportEscape[$reportFrameworkSymbols[#]["Name"]]}&/@keys]]];

(* A report shows an expression in full up to a size budget. A larger
   expression keeps its integrals, domains, measures and visible factors;
   every remaining part above the budget is named E_k and summarized after
   the formula by its additive terms, functions and size. The stage data
   keep the complete expression; nothing is evaluated or simplified here. *)
$reportExpressionBudget=600;
$reportParts={};
reportTeX[Indexed["ReportExpression",{k_Integer}]] := (reportFramework["ReportPart"];"\\mathcal E_{"<>ToString[k]<>"}");
reportAbbreviate[expression_] := Module[{walk},
  walk[e_] := Which[
    LeafCount[e]<=$reportExpressionBudget,e,
    Head[e]===ScalarIntegral,ScalarIntegral[ObjectPart[e, 1],Replace[ObjectPart[e, 2],d_List:>walk/@d,{1}],walk[ObjectPart[e, 3]],ObjectPart[e, 4]],
    Head[e]===ConditionalExpression,ConditionalExpression[walk[ObjectPart[e, 1]],walk[ObjectPart[e, 2]]],
    Head[e]===Times,walk/@e,
    True,AppendTo[$reportParts,e];Indexed["ReportExpression",{Length[$reportParts]}]];
  walk[expression]];
reportBoundedTeX[expression_] := reportTeX[reportAbbreviate[expression]];
(* The functions of a part with their counts, master and shared functions by
   their report names. *)
reportPartFunctions[part_] := StringRiffle[KeyValueMap[reportFunctionName[#1]<>If[#2>1," \[Times] "<>ToString[#2],""]&,
  Counts[Cases[part,f_[___]/;Head[f]===Symbol && !MemberQ[{Plus,Times,Power,List,Rule,And,Or,Not,
      Equal,Unequal,Less,LessEqual,Greater,GreaterEqual,Inequality,Element,Dot,Indexed,Complex,Rational},f] &&
    (Context[f]=!="System`" || MemberQ[Attributes[f],NumericFunction]):>f,{0,Infinity},Heads->False]]],", "];
reportFunctionName[f_Symbol] := Which[
  StringMatchQ[SymbolName[f],"master$"~~DigitCharacter..],reportFramework["MasterFunction"];reportMath[reportLocalName[f,"M"]],
  Context[f]==="EFTrix`ScalarFunctions`",reportFramework["SharedFunction"];reportMath[reportLocalName[f,"F"]],
  True,reportEscape[SymbolName[f]]];
(* The parts named since the last call, as a table; the list is then reset. *)
reportPartsHTML[] := With[{parts=$reportParts},$reportParts={};
  If[parts==={},"","<details><summary>"<>ToString[Length[parts]]<>
    " abbreviated part(s); the complete expression is in the stage data</summary>"<>
    reportHTMLTable[{"Part","Additive terms","Functions","Leaf count"},
      MapIndexed[{reportMath["\\mathcal E_{"<>ToString[FirstArgument[#2]]<>"}"],
        ToString[If[Head[#1]===Plus,Length[#1],1]],reportPartFunctions[#1],
        ToString[LeafCount[#1]]}&,parts]]<>"</details>"]];
reportDisplay[s_String] := "<div class='formula'>\\["<>reportEscape[s]<>"\\]</div>";
reportHTMLTable[headers_List,rows_List] := "<table><thead><tr>"<>
  StringJoin[("<th>"<>reportEscape[#]<>"</th>")&/@headers]<>"</tr></thead><tbody>"<>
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
reportFactors[Inactive[Apply][Times, x_List]] := Flatten[reportFactors/@x,1];
reportFactors[x_Times] := Flatten[reportFactors/@(ExpressionArguments[x]),1];
reportFactors[Inactive[Total][x_List]] := Module[{terms=DeleteCases[x,0|
    Inactive[Power][0, (_Integer?Positive)]]},
  If[Length[terms]===1,reportFactors[FirstArgument[terms]],{Inactive[Total][terms]}]];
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
      MatchQ[f,_Real] && TrueQ[f<0],sign=-sign;AppendTo[n,reportTeX[-f]],
      MatchQ[f,Inactive[Power][_,_Integer?Negative]|Power[_,_Integer?Negative]],
        {b,e}=ExpressionArguments[f];AppendTo[d,If[e===-1,
          If[MatchQ[b,(_?(RecordQ["Sum"]))|_Plus],"\\left("<>reportTeX[b]<>"\\right)",reportTeX[b]],reportPower[b,-e]]],
      MatchQ[f,(KeyValuePattern[{"Base" -> _, "Multiplicity" -> _Integer, "Prescription" -> _?(RecordQ["PolePrescription"])}]?(RecordQ["ScalarPropagatorDenominator"]))],
        AppendTo[d,reportBoundary[ObjectPart[f, 1],ObjectPart[f, 2],ObjectPart[f, 3],1]],
      MatchQ[f,(KeyValuePattern[{"Momentum" -> _?(RecordQ["Momentum"]), "Mass" -> _, "Multiplicity" -> _Integer, "Prescription" -> _?(RecordQ["PolePrescription"])}]?(RecordQ["PropagatorDenominator"]))],
        AppendTo[d,reportBoundary[Inactive[Total][{<|"Metric" -> ObjectPart[f, 1, 2], "LeftVector" -> ObjectPart[f, 1], "RightVector" -> ObjectPart[f, 1]|>,
          Inactive[Apply][Times, {-1,Inactive[Power][ObjectPart[f, 2], 2]}]}],ObjectPart[f, 3],ObjectPart[f, 4],1]],
      True,AppendTo[n,If[MatchQ[f,(_?(RecordQ["Sum"]))|_Plus],
        "\\left("<>reportTeX[f]<>"\\right)",reportTeX[f]]]
    ],{f,factors}];
  If[MemberQ[n,"0"],Return["0"]];
  n=SortBy[n,{StringLength,Identity}];d=SortBy[d,{StringLength,Identity}];
  If[n==={},n={"1"}];
  If[sign===-1,"-",""]<>If[d==={},StringRiffle[n,"\\,"],
    "\\frac{"<>StringRiffle[n,"\\,"]<>"}{"<>StringRiffle[d,"\\,"]<>"}"]
];
reportSum[x_List] := Module[{terms=DeleteCases[x,0],strings},
  terms=Join[Select[terms,!MatchQ[#,_Integer|_Rational]&],
    Select[terms,MatchQ[#,_Integer|_Rational]&]];
  If[terms==={},Return["0"]];strings=DeleteCases[reportTeX/@terms,"0"];
  If[strings==={},Return["0"]];
  strings=SortBy[strings,{StringLength,Identity}];
  FirstArgument[strings]<>StringJoin[If[StringStartsQ[#,"-"]," - "<>StringDrop[#,1]," + "<>#]&/@Rest[strings]]
];
reportTeX[Inactive[Total][x_List]] := reportSum[x];
reportTeX[x_Plus] := reportSum[ExpressionArguments[x]];
reportTeX[Inactive[Apply][Times, x_List]] := reportProduct[x];
reportTeX[x_Times] := reportProduct[ExpressionArguments[x]];
reportTeX[(KeyValuePattern[{"AlgebraSpace" -> _, "OrderedFactors" -> x_List}]?(RecordQ["NCProduct"]))] := StringRiffle[
  If[MatchQ[#,(_?(RecordQ["Sum"]))|_Plus],"\\left("<>reportTeX[#]<>"\\right)",reportTeX[#]]&/@x,"\\,"];
(* Collect rational coefficients of affine scalar arguments for typesetting.
   This is exact arithmetic, with no integral, limit or branch transformation. *)
reportAffineScalar[x_] := Module[{symbols,coefficients},
  If[!MatchQ[x,_Plus|_Times],Return[x]];
  symbols=DeleteDuplicates@Cases[x,s_Symbol/;!MemberQ[Attributes[s],Constant],{0,Infinity}];
  If[symbols==={} || !PolynomialQ[x,symbols],Return[x]];
  coefficients=CoefficientRules[x,symbols];
  If[AllTrue[coefficients,Total[FirstArgument[#]]<=1 && MatchQ[Last[#],_Integer|_Rational]&],Together[x],x]
];
reportPower[b_,e_] := Module[{base=reportTeX[b]},
  If[MatchQ[b,(_?(RecordQ["Sum"]))|_Plus|(_?(RecordQ["Product"]))|_Times|(_?(RecordQ["ScalarProduct"]))|_Dot] &&
      !(StringStartsQ[base,"\\left("] && StringEndsQ[base,"\\right)"]),
    base="\\left("<>base<>"\\right)"];
  "{"<>base<>"}^{"<>reportTeX[reportAffineScalar[e]]<>"}"
];
reportTeX[Power[b_,e_]] := reportPower[b,e];
reportTeX[Inactive[Power][b_, e_]] := reportPower[b,e];
reportTeX[Inactive[Power][b:(_Integer|_Rational), e_Integer]] := reportTeX[b^e];
reportFunction[name_String,args_List] := name<>"\\!\\left("<>StringRiffle[reportTeX[reportAffineScalar[#]]&/@args,","]<>"\\right)";
reportTeX[Inactive[Exp][x_]] := "e^{"<>reportTeX[x]<>"}";
reportTeX[Inactive[Log][x_]] := reportFunction["\\log",{x}];
reportTeX[Inactive[Gamma][x_]] := reportFunction["\\Gamma",{x}];
reportTeX[Inactive[Abs][x_]] := "\\left|"<>reportTeX[x]<>"\\right|";
reportTeX[Inactive[BesselJ][n_, x_]] := reportFunction["J_{"<>reportTeX[n]<>"}",{x}];
reportTeX[Inactive[BesselK][n_, x_]] := reportFunction["K_{"<>reportTeX[n]<>"}",{x}];
reportHypergeometric[a_List,b_List,z_,regularized : (True|False) : False] :=
  "{}_{"<>ToString[Length[a]]<>"}"<>If[regularized,"\\widetilde{F}","F"]<>"_{"<>ToString[Length[b]]<>"}\\!\\left(\\begin{matrix}"<>
    StringRiffle[reportTeX[reportAffineScalar[#]]&/@a,","]<>"\\\\"<>StringRiffle[reportTeX[reportAffineScalar[#]]&/@b,","]<>
    "\\end{matrix};\\,"<>reportTeX[z]<>"\\right)";
reportTeX[HypergeometricPFQ[a_List,b_List,z_]] := reportHypergeometric[a,b,z];
reportTeX[Hypergeometric2F1[a_,b_,c_,z_]] := reportHypergeometric[{a,b},{c},z];
reportTeX[AppellF1[a_,b1_,b2_,c_,x_,y_]] := reportAppell[a,b1,b2,c,x,y];
reportAppell[a_,b1_,b2_,c_,x_,y_] :=
  "F_1\\!\\left("<>reportTeX[reportAffineScalar[a]]<>";"<>
    StringRiffle[reportTeX[reportAffineScalar[#]]&/@{b1,b2},","]<>";"<>
    reportTeX[reportAffineScalar[c]]<>";\\,"<>reportTeX[x]<>",\\,"<>reportTeX[y]<>"\\right)";
reportTeX[Hypergeometric1F1[a_,b_,z_]] := reportHypergeometric[{a},{b},z];
reportTeX[Hypergeometric0F1[b_,z_]] := reportHypergeometric[{},{b},z];
reportTeX[CelestialFourierKernel[dT_,w_,_,_,singles_,pairs_]] :=
  reportFunction["\\mathcal K^{\\rm cel}_{"<>reportTeX[dT]<>"}",Join[{w},singles,pairs]];
reportTeX[CelestialFourierRemainder[dT_,w_,_,_,singles_,pairs_]] :=
  reportFunction["\\Delta^{\\rm cel}_{"<>reportTeX[dT]<>"}",Join[{w},singles,pairs]];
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

reportTeX[Indexed["DiskFraction",{i_Integer}]] := "x_{"<>ToString[i]<>"}";
reportDiskWeight[f_Function] := reportTeX[f[Indexed["DiskFraction",{1}],Indexed["DiskFraction",{2}]]];
reportDiskWeight[1]="1";
reportDiskWeight[{mask:{_,_,_},d_Integer}] := "x_{3}^{"<>
  ToString[-d]<>"}\\,("<>StringRiffle[ToString/@mask,","]<>")";
reportDiskSymbol[l_,m_,f_,z_,s_] := "\\mathcal{D}_{"<>ToString[l]<>","<>ToString[m]<>"}\\!\\left["<>
  reportDiskWeight[f]<>"\\right]\\!\\left("<>reportTeX[z]<>","<>reportTeX[s]<>"\\right)";
reportTeX[SimplexDiskMoment[n_Integer,l_,m_,f_,z_,s_]] :=
  "\\left[\\nu^{"<>ToString[n]<>"}\\right]"<>reportDiskSymbol[l,m,f,z,s];
reportTeX[SimplexDiskGerm[v_,0,l_,m_,f_,z_,s_]] :=
  "\\left("<>reportTeX[v]<>"\\right)^{"<>ToString[3-l]<>"}"<>reportDiskSymbol[l,m,f,z,s]<>
   "\\big|_{\\nu="<>reportTeX[v]<>"}";
reportTeX[r_RadialSliceDensity] := reportBoundedTeX[Normal[r]];
reportTeX[EulerFractionGerm[a_,0,i_,j_,p_,s_,z_]] :=
  reportFunction["\\mathcal{E}_{"<>StringRiffle[ToString/@{i,j,p,s},","]<>"}",{a,z}];
reportTeX[EulerFractionMoment[k_Integer,i_,j_,p_,s_,z_]] :=
  "\\left[a^{"<>ToString[k]<>"}\\right]"<>
    "\\mathcal{E}_{"<>StringRiffle[ToString/@{i,j,p,s},","]<>"}\\!\\left(a,"<>reportTeX[z]<>"\\right)";
reportTeX[UnitIntervalPlus[z_,f_Function]] := "\\left["<>reportTeX[f[z]]<>"\\right]_{+}";
reportTeX[RadialBoundaryMoment[p_,k_,bounds_List]] :=
  "\\mathcal{B}_{"<>reportTeX[p]<>","<>ToString[k]<>"}\\!\\left("<>
    StringRiffle[("("<>reportTeX[First[#]]<>","<>reportTeX[Last[#]]<>")")&/@bounds,","]<>"\\right)";
reportTeX[EndpointPlusPower[u_,a_,k_Integer?NonNegative]] :=
  "\\left[" <> reportTeX[If[k === 0,1,Log[u]^k] u^(a-1)] <> "\\right]_{+}";
reportTeX[Inactive[DiracDelta][x_]] := reportFunction["\\delta",{x}];
reportTeX[Inactive[HeavisideTheta][x_]] := reportFunction["\\theta",{x}];
reportTeX[(KeyValuePattern[{"PositiveEnergyVector" -> x_}]?(RecordQ["PositiveEnergyTheta"]))] := reportFunction["\\theta_+",{x}];
reportTeX[(KeyValuePattern[{"OnShellMomentum" -> p_, "Mass" -> m_}]?(RecordQ["OnShellDelta"]))] := With[
  {space=FirstCase[p,(KeyValuePattern[{"VectorLabel" -> _, "VectorSpace" -> space_?(RecordQ["AlgebraSpace"])}]?(RecordQ["Momentum"])):>space,None,{0,Infinity}]},
  If[space===None,Throw[Failure["UnsupportedReportMathematics",<|"ExpressionHead"->"OnShellDelta"|>],reportTag]];
  reportFunction["\\delta",{Inactive[Total][{<|"Metric" -> space, "LeftVector" -> p, "RightVector" -> p|>,Inactive[Apply][Times, {-1,Inactive[Power][m, 2]}]}]}]];
reportTeX[(KeyValuePattern[{"LeftPosition" -> a_, "RightPosition" -> b_}]?(RecordQ["PositionDifference"]))] := reportSum[{a,Inactive[Apply][Times, {-1,b}]}];
reportTeX[x:(KeyValuePattern[{"VectorLabel" -> p_, "VectorSpace" -> _?(RecordQ["AlgebraSpace"])}]?(RecordQ["Momentum"]))] := If[KeyExistsQ[$reportLocalNames,reportKey[x]],
  $reportLocalNames[reportKey[x]],If[KeyExistsQ[$reportNames,reportKey[p]],reportName[p],reportLocalName[p,"p"]]];
reportTeX[x_?(RecordQ["LightConeDirection"])] := reportName[x];
reportTeX[x_?(RecordQ["ExternalVector"])] := reportName[x];
reportTeX[x_?(RecordQ["Index"])] := reportLocalName[x,"a"];
reportVectorFactor[x_] := If[MatchQ[x,(_?(RecordQ["Sum"]))|_Plus|(_?(RecordQ["Product"]))|_Times],
  "\\left("<>reportTeX[x]<>"\\right)",reportTeX[x]];
(* The unadorned metric g uses the ordinary scalar-product notation. Other
   declared metric labels stay explicit so distinct bilinear forms are not
   conflated. This changes notation only, including for a squared norm. *)
reportScalarProduct[a_,b_,metric_String] := If[metric==="g",
  If[a===b,"{"<>reportVectorFactor[a]<>"}^{2}",
    "\\left("<>reportVectorFactor[a]<>"\\!\\cdot\\!"<>reportVectorFactor[b]<>"\\right)"],
  "\\left\\langle "<>reportTeX[a]<>" , "<>reportTeX[b]<>"\\right\\rangle_{"<>metric<>"}"];
reportTeX[(KeyValuePattern[{"Metric" -> space_, "LeftVector" -> a_, "RightVector" -> b_}]?(RecordQ["ScalarProduct"]))] :=
  reportScalarProduct[a,b,reportPresentation[space]["TeX"]];
reportTeX[(KeyValuePattern[{"BoundarySign" -> s:(-1|0|1)}]?(RecordQ["PolePrescription"]))] := Switch[s,-1,"-i0",1,"+i0",0,"0"];
reportBoundary[b_,n_,(KeyValuePattern[{"BoundarySign" -> s:(-1|0|1)}]?(RecordQ["PolePrescription"])),w_] :=
  "\\left("<>reportTeX[b]<>If[s===0,"",If[s===1,"+","-"]<>"i"<>
    If[w===1,"","\\left("<>reportTeX[w]<>"\\right)"]<>"0"]<>
    "\\right)"<>If[n===1,"","^{"<>ToString[n]<>"}"];
reportTeX[(KeyValuePattern[{"Base" -> b_, "Multiplicity" -> n_Integer, "Prescription" -> p_?(RecordQ["PolePrescription"])}]?(RecordQ["ScalarPropagatorDenominator"]))] :=
  "\\frac{1}{"<>reportBoundary[b,n,p,1]<>"}";
reportTeX[(KeyValuePattern[{"Momentum" -> p_, "Mass" -> m_, "Multiplicity" -> n_Integer, "Prescription" -> s_?(RecordQ["PolePrescription"])}]?(RecordQ["PropagatorDenominator"]))] := With[
  {space=FirstCase[p,(KeyValuePattern[{"VectorLabel" -> _, "VectorSpace" -> space_?(RecordQ["AlgebraSpace"])}]?(RecordQ["Momentum"])):>space,None,{0,Infinity}]},
  If[space===None,Throw[Failure["UnsupportedReportDenominator",<||>],reportTag]];
  "\\frac{1}{"<>reportBoundary[Inactive[Total][{<|"Metric" -> space, "LeftVector" -> p, "RightVector" -> p|>,Inactive[Apply][Times, {-1,Inactive[Power][m, 2]}]}],n,s,1]<>"}"];
(* Cut-state constraints and transverse projections are shown through their
   own mathematical definitions, not a separate report formula. *)
reportTeX[x_?(RecordQ["CutStateConstraintDelta"])] := reportTeX[cutStateConstraintDeltaExpression[x]];
reportTeX[(KeyValuePattern[{"Tensor" -> "TransverseMomentumProjection", "Indices" -> {}, "Arguments" -> {v_}, "Properties" -> _Association}]?(RecordQ["Tensor"]))] :=
  "{"<>reportVectorFactor[v]<>"}_{\\perp}";
reportTeX[(KeyValuePattern[{"Tensor" -> "TransverseVectorDelta", "Indices" -> {}, "Arguments" -> {v_}, "Properties" -> _Association}]?(RecordQ["Tensor"]))] :=
  "\\delta_{\\perp}\\!\\left("<>reportTeX[v]<>"\\right)";
reportTeX[(KeyValuePattern[{"Tensor" -> _, "Indices" -> {}, "Arguments" -> args_List, "Properties" -> d_Association}]?(RecordQ["Tensor"]))] := Switch[Lookup[d,"AlgebraRole",None],
  "LinearDenominator",
    If[Length[args]=!=3,Throw[Failure["UnsupportedReportDenominator",<||>],reportTag]];
    reportBoundary[<|"Metric" -> Lookup[d,"TensorSpace",Lookup[d,"Space",None]], "LeftVector" -> ObjectPart[args, 1], "RightVector" -> ObjectPart[args, 2]|>,
      1,ObjectPart[args, 3],Lookup[d,"BoundaryWidthWeight",1]],
  "ScalarDenominator",
    If[Length[args]=!=2,Throw[Failure["UnsupportedReportDenominator",<||>],reportTag]];
    reportBoundary[ObjectPart[args, 1],1,ObjectPart[args, 2],Lookup[d,"BoundaryWidthWeight",1]],
  "MomentumMeasure",reportDifferential[FirstArgument[args],d["Dimension"]],
  _,Throw[Failure["UnsupportedReportTensor",<||>],reportTag]];
reportDifferential[v_,dim_] := "\\mathrm d"<>If[dim===1,"","^{"<>reportTeX[dim]<>"}"]<>"\\!"<>reportTeX[v];
reportTeX[(KeyValuePattern[{"TraceSpace" -> space_, "Trace" -> x_}]?(RecordQ["Trace"]))] := reportFunction["\\operatorname{tr}_{"<>
  Lookup[reportPresentation[space],"TeX",""]<>"}",{x}];
(* Element[a|b,domain] states that each of a and b lies in the domain. *)
reportTeX[x_Alternatives] := StringRiffle[reportTeX/@(ExpressionArguments[x]),",\\,"];
reportTeX[x:(Equal|Unequal|Less|LessEqual|Greater|GreaterEqual|And|Or|Element)[__]] :=
  StringRiffle[reportTeX/@(ExpressionArguments[x]),Switch[Head[x],Equal,"=",Unequal,"\\ne ",Less,"<",LessEqual,"\\le ",
    Greater,">",GreaterEqual,"\\ge ",And,"\\;\\land\\;",Or,"\\;\\lor\\;",Element,"\\in "]];
reportTeX[Not[value_]] := "\\neg\\left("<>reportTeX[value]<>"\\right)";
reportTeX[Boole[condition_]] := "\\mathbf{1}_{\\left\\{"<>reportTeX[condition]<>"\\right\\}}";
reportTeX[mplG[w_List,x_]] := "G\\left("<>StringRiffle[reportTeX/@w,","]<>";"<>reportTeX[x]<>"\\right)";
reportTeX[value_Inequality] := reportTeX[And @@
  (Apply[ObjectPart[#, 2], ObjectPart[#, {1,3}]] & /@ Partition[ExpressionArguments[value],3,2])];
reportTeX[ConditionalExpression[value_, condition_]] :=
  reportTeX[value]<>"\\quad\\left(\\text{valid for }"<>reportTeX[condition]<>"\\right)";
reportTeX[value_Piecewise] := "\\begin{cases}"<>
  StringRiffle[(reportTeX[ObjectPart[#, 1]]<>" & "<>reportTeX[ObjectPart[#, 2]])& /@ ObjectPart[value, 1],"\\\\"]<>
  "\\\\"<>reportTeX[If[Length[value]===2,ObjectPart[value, 2],0]]<>" & \\text{otherwise}\\end{cases}";
reportTeX[Exp[x_]] := "e^{"<>reportTeX[x]<>"}";
reportTeX[x:(Log|Abs|Sin|Cos|Tan|ArcSin|Gamma|Beta|Zeta|BesselJ|BesselK|DiracDelta|HeavisideTheta|Conjugate|Re|Im)[__]] :=
  reportFunction[Switch[Head[x],Log,"\\log",Abs,"\\operatorname{abs}",Sin,"\\sin",Cos,"\\cos",Tan,"\\tan",
    ArcSin,"\\arcsin",Gamma,"\\Gamma",Beta,"\\mathrm B",Zeta,"\\zeta",BesselJ,"J",BesselK,"K",DiracDelta,"\\delta",
    HeavisideTheta,"\\theta",Conjugate,"\\operatorname{conj}",Re,"\\operatorname{Re}",Im,"\\operatorname{Im}"],ExpressionArguments[x]];
reportTeX[PolyGamma[0,x_]] := reportFunction["\\psi",{x}];
(* A master function declared in Functions is shown by a local name M_n. *)
reportTeX[x:(f_Symbol[__])] /; StringMatchQ[SymbolName[f],"master$"~~DigitCharacter..] :=
  (reportFramework["MasterFunction"];reportFunction[reportLocalName[f,"M"],ExpressionArguments[x]]);
(* A shared scalar function declared in Functions is shown by a local name
   F_n; its definition, ordinary arithmetic of its arguments, is in the
   stage data. *)
reportTeX[x:(f_Symbol[___])] /; Context[f]==="EFTrix`ScalarFunctions`" :=
  (reportFramework["SharedFunction"];reportFunction[reportLocalName[f,"F"],ExpressionArguments[x]]);
reportTeX[PolyGamma[n_,x_]] := reportFunction["\\psi^{("<>reportTeX[n]<>")}",{x}];
reportTeX[ScalarIntegral[variables_List,domains_List,integrand_,_Association]] :=
 Block[{$reportLocalNames=$reportLocalNames,$reportLocalCounts=$reportLocalCounts},Module[{measure},
  KeyDropFrom[$reportLocalNames,reportKey /@ variables];
  Scan[reportLocalName[#,"s"]&,variables];
  measure=StringJoin[reportDifferential[#,1]& /@ variables];
  StringJoin[MapThread[If[MatchQ[#2,{_,_}],
    "\\int_{"<>reportTeX[ObjectPart[#2, 1]]<>"}^{"<>reportTeX[ObjectPart[#2, 2]]<>"}",
    "\\int_{"<>reportDomain[#2,#1]<>"}"]&,{variables,domains}]]<>
    "\\left["<>reportTeX[integrand]<>"\\right]"<>measure
]];
reportTeX[Dot[a_,g_Symbol,b_]] := reportScalarProduct[a,b,reportTeX[g]];
reportTeX[x_Dot] := StringRiffle[reportVectorFactor/@(ExpressionArguments[x]),"\\,"];
reportTeX[Indexed[v_,{i_Integer}]] := "{"<>reportVectorFactor[v]<>"}_{"<>ToString[i]<>"}";
reportTeX[BoundaryValuePower[b_,p_,s_,w_]] := "\\left("<>reportTeX[b]<>
  If[s===0,"",If[s===1,"+","-"]<>If[w===1,"",reportTeX[w]]<>"i0"]<>"\\right)^{"<>reportTeX[p]<>"}";
reportTeX[Inactive[DiracDelta][(KeyValuePattern[{"Vector"->v_,"Dimension"->d_}]?(RecordQ["VectorDelta"]))]] :=
  "\\delta^{("<>reportTeX[d]<>")}"<>"\\!\\left("<>reportTeX[v]<>"\\right)";
reportTeX[(Inactive[DiracDelta][(KeyValuePattern[{"Tensor" -> "DirectionDelta", "Indices" -> {}, "Arguments" -> {n_, _, v_}, "Properties" -> _Association}]?(RecordQ["Tensor"]))])|
    DirectionDelta[n_,_,v_,_]] :=
  "\\delta_{\\Omega}\\!\\left(\\widehat{"<>reportVectorFactor[v]<>"}-\\widehat{"<>reportVectorFactor[n]<>"}\\right)";
reportTeX[Inactive[IdentityMatrix][d_]] := "\\mathbf{1}_{"<>reportTeX[d]<>"}";
reportTeX[Inactive[TensorProduct][a_,b_]] := reportVectorFactor[a]<>"\\otimes "<>reportVectorFactor[b];
reportTeX[x_] := Throw[Failure["UnsupportedReportMathematics",<|"ExpressionHead"->Head[x]|>],reportTag];
reportDomain["Positive",v_] := reportTeX[v]<>">0";
reportDomain["Full",_] := "\\text{Full space}";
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
    {reportMath[p["TeX"]],reportEscape[p["Name"]]}]],
    DeleteDuplicates[Replace[fields,{field_,("Incoming"|"Outgoing")}:>field,{1}]]];
  If[rows==={},"","<section id='fields'><h2>Fields</h2>"<>
    reportHTMLTable[{"Symbol","Field"},rows]<>"</section>"]
];

reportSource[d_Association] := Module[{s=d["Source"],model=d["Model"]},
  "<p class='eyebrow'>"<>reportEscape[model["Name"]]<>"</p><h1>"<>
    reportEscape[s["Name"]]<>"</h1><p>"<>reportEscape[Lookup[s,"Description",""]]<>"</p>"<>
    StringJoin[reportDisplay/@Lookup[s,"Definitions",{}]]
];
reportConventions[d_Association] := Module[{geometry={},rows,p,assumptions,objects},
  Do[
    If[KeyExistsQ[space,"GramRules"],
      Scan[AppendTo[geometry,reportTeX[FirstArgument[#]]<>"="<>reportTeX[Last[#]]]&,space["GramRules"]],
    Scan[AppendTo[geometry,reportTeX[<|"Metric" -> space, "LeftVector" -> ObjectPart[#, 1], "RightVector" -> ObjectPart[#, 2]|>]<>"="<>reportTeX[ObjectPart[#, 3]]]&,
      Lookup[algebraSpaceData[space],"BasisScalarProducts",{}]]],
    {space,d["Spaces"]}];
  objects=Association[Map[Function[obj,Switch[ExpressionForm[obj],
    "ScalarParameter",reportKey[obj["Declaration"]["Expression"]]->obj["Declaration"],
    "ExternalVector",reportKey[obj]->obj["Declaration"],
    _,reportKey[obj["Expression"]]->obj]],$reportParameters]];
  (* Geometry and source formula rendering mark shared symbols as used before
     the single notation table is constructed. *)
  rows=Map[Function[k,p=$reportNames[k];
    {reportMath[p["TeX"]],reportEscape[p["Name"]]<>
      If[KeyExistsQ[p,"Description"],"<br>"<>reportEscape[p["Description"]],""]<>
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
    StringRiffle[KeyValueMap["<a href='"<>reportEscape[#2]<>"'>"<>
      reportEscape[#1]<>"</a>"&,present]," "]<>"</nav>"]
];

Options[reportDocument]={"ProgressiveMath"->False};
reportDocument[title_String,body_String,OptionsPattern[]] := With[
  {progressive=TrueQ[OptionValue["ProgressiveMath"]]},
  "<!doctype html><html lang='en'><head><meta charset='utf-8'>" <>
  "<meta name='viewport' content='width=device-width,initial-scale=1'><title>"<>reportEscape[title]<>"</title>"<>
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
      "<script defer src='https://cdn.jsdelivr.net/npm/mathjax@3.2.2/es5/tex-svg.js' onerror='MathReport.failed()'></script>",
    "<script>window.MathJax={tex:{inlineMath:[['\\\\(','\\\\)']],displayMath:[['\\\\[','\\\\]']]},svg:{fontCache:'global'}};</script>"<>
      "<script defer src='https://cdn.jsdelivr.net/npm/mathjax@3.2.2/es5/tex-svg.js'></script>"]<>
  "</head><body><main>"<>body<>"</main>"<>
    If[progressive,"<script>MathReport.start();</script>",""]<>"</body></html>"
];
