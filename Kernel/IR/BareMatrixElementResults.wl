(* The mathematical result stays compact. Report context contains only declared
   notation, the requested order and readable input groups, never source trees. *)
ClearAll[bareResultPresentationQ,bareResultReportContextQ,
  ValidateBareMatrixElementResult,BareMatrixElementValue];

bareResultPresentationQ[d_Association] :=
  Sort[Keys[d]]===Sort[{"Model","Source","Parameters","Symbols"}] &&
  irPresentationQ[d["Model"]] && irPresentationQ[d["Source"]] &&
  MatchQ[d["Parameters"],{(_IRScalarParameter|_IRExternalVector)...}] &&
  AllTrue[d["Parameters"],irPresentationQ[reportPresentation[#]]&] &&
  ListQ[d["Symbols"]] && AllTrue[d["Symbols"],irPresentationSymbolQ];
bareResultPresentationQ[_] := False;

bareResultReportContextQ[c_Association] := Module[{groups,numbers},
  If[Sort[Keys[c]]=!=Sort[{"LoopOrder","EFTPower","Presentation","IntegralCount","IntegralGroups"}] ||
      !IntegerQ[c["LoopOrder"]] || c["LoopOrder"]<0 ||
      !IntegerQ[c["IntegralCount"]] || c["IntegralCount"]<1 ||
      !(c["EFTPower"]===None || NumberQ[c["EFTPower"]]) ||
      !bareResultPresentationQ[c["Presentation"]],Return[False]];
  groups=c["IntegralGroups"];
  If[!ListQ[groups] || groups==={} ||
      !AllTrue[groups,ListQ[#] && #=!={} && VectorQ[#,IntegerQ] && Min[#]>0 && OrderedQ[#]&],
    Return[False]];
  numbers=Flatten[groups];
  Sort[numbers]===Range[c["IntegralCount"]] && OrderedQ[First/@groups]
];
bareResultReportContextQ[_] := False;

ValidateBareMatrixElementResult[result:BareMatrixElementResult[data_Association]] := Module[{signature,check},
  If[Sort[Keys[data]]=!=Sort[{"SourceSignature","MatrixElement","ReportContext"}] ||
      !bareResultReportContextQ[data["ReportContext"]],
    Return[Failure["InvalidBareMatrixElementResultFields",<||>]]];
  signature=stageResultSourceSignature[];If[FailureQ[signature],Return[signature]];
  If[data["SourceSignature"]=!=signature,Return[Failure["BareMatrixElementResultSourceMismatch",<||>]]];
  check=ValidateBareMatrixElementIR[data["MatrixElement"]];
  If[FailureQ[check],check,result]
];
ValidateBareMatrixElementResult[_] := Failure["BareMatrixElementResultRequired",<||>];

BareMatrixElementValue[BareMatrixElementResult[data_Association]] :=
  If[MatchQ[Lookup[data,"MatrixElement",None],BareMatrixElementIR["IntegratedBareMatrixElement",_Association]],
    data["MatrixElement"],Failure["BareMatrixElementValueRequired",<||>]];
BareMatrixElementValue[___] := Failure["BareMatrixElementResultRequired",<||>];
