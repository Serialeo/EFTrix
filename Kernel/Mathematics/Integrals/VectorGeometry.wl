(* Finite-dimensional bilinear algebra with a symbolic dimension. All facts
   are supplied in the mathematical integral; there is no model registry. *)
ClearAll[vectorIntegralScope,vectorIntegralDot,vectorIntegralPrimitiveDot,
  vectorIntegralTerms,vectorIntegralNormalize,vectorIntegralContainsQ,
  vectorIntegralDimension,vectorIntegralEnergy,vectorIntegralInvariantConditions];
SetAttributes[vectorIntegralScope,HoldRest];
vectorIntegralScope[input_Association,body_] := Block[
  {$vectorGeometry=input["Geometry"],$vectorParameters=input["Parameters"]},body];
vectorIntegralTerms[vector_] := Module[{variables=Keys[$vectorGeometry["Vectors"]],rules},
  rules=CoefficientRules[Expand[vector],variables];
  ({Last[#],variables[[First@FirstPosition[First[#],1]]]}&)/@
    Select[rules,Total[First[#]]===1&]
];
vectorIntegralContainsQ[expression_,variables_List] := !FreeQ[expression,Alternatives@@variables];
vectorIntegralPrimitiveDot[g_,a_,b_] := Module[{metric=$vectorGeometry["Metrics"][g],rule,va,vb,subspaces},
  rule=SelectFirst[metric["GramRules"],MemberQ[{Dot[a,g,b],Dot[b,g,a]},First[#]]&,None];
  If[rule=!=None,Return[Last[rule]]];
  va=$vectorGeometry["Vectors"][a];vb=$vectorGeometry["Vectors"][b];
  subspaces=Select[{va["Metric"],vb["Metric"]},Lookup[$vectorGeometry["Metrics"][#],"ParentSpace",None]===g&];
  If[AnyTrue[subspaces,Function[s,With[{orthogonal=$vectorGeometry["Metrics"][s]["OrthogonalTo"]},
      (va["Metric"]===s&&MemberQ[orthogonal,b])||(vb["Metric"]===s&&MemberQ[orthogonal,a])]]],Return[0]];
  With[{pair=Sort[{a,b}]},Dot[pair[[1]],g,pair[[2]]]]
];
vectorIntegralDot[g_,left_,right_] := Module[{metric=$vectorGeometry["Metrics"][g],a,b,parent,basis,gram},
  If[left===0||right===0,Return[0]];
  If[KeyExistsQ[metric,"ParentSpace"],
    parent=metric["ParentSpace"];basis=metric["OrthogonalTo"];
    gram=Table[vectorIntegralDot[parent,a,b],{a,basis},{b,basis}];
    Return[(vectorIntegralDot[parent,left,right]-
      (vectorIntegralDot[parent,left,#]&/@basis).Inverse[gram].
      (vectorIntegralDot[parent,#,right]&/@basis))/metric["EuclideanNormFactor"]]];
  a=vectorIntegralTerms[left];b=vectorIntegralTerms[right];
  Total@Flatten[Table[x[[1]] y[[1]] vectorIntegralPrimitiveDot[g,x[[2]],y[[2]]],{x,a},{y,b}]]
];
vectorIntegralNormalize[expression_] := expression/.
  dot:Dot[a_,g_,b_]/;KeyExistsQ[$vectorGeometry["Metrics"],g]:>vectorIntegralDot[g,a,b];
vectorIntegralEnergy[vector_] := Module[{future=$vectorGeometry["FutureDirections"],g,time,norm,terms},
  If[future==={},Return[Indexed[vector,1]]];
  g=$vectorGeometry["Vectors"][First[future]]["Metric"];time=Total[future];
  norm=vectorIntegralDot[g,time,time];
  If[TrueQ[norm>0],Return[vectorIntegralDot[g,time,vector]/Sqrt[norm]]];
  terms=vectorIntegralTerms[vector];Total[#[[1]]Indexed[#[[2]],1]&/@terms]
];
vectorIntegralDimension[expression_] := Which[
  NumberQ[expression],0,
  KeyExistsQ[$vectorParameters,expression],$vectorParameters[expression]["MassDimension"],
  KeyExistsQ[$vectorGeometry["Vectors"],expression],$vectorGeometry["Vectors"][expression]["MassDimension"],
  Head[expression]===Times,Total[vectorIntegralDimension/@(List@@expression)],
  Head[expression]===Plus,vectorIntegralDimension[First[expression]],
  Head[expression]===Power&&NumberQ[Last[expression]],Last[expression]vectorIntegralDimension[First[expression]],
  MatchQ[expression,Dot[_,_,_]],vectorIntegralDimension[expression[[1]]]+vectorIntegralDimension[expression[[3]]],
  True,0];
vectorIntegralInvariantConditions[dot:Dot[a_,g_,b_]] := Module[{v,w,m,sign},
  v=$vectorGeometry["Vectors"][a];w=$vectorGeometry["Vectors"][b];
  If[Lookup[v,"Domain",None]=!=Reals||Lookup[w,"Domain",None]=!=Reals,Return[True]];
  If[a=!=b||v["Metric"]=!=w["Metric"],Return[Element[dot,Reals]]];
  m=$vectorGeometry["Metrics"][v["Metric"]];
  sign=Which[Lookup[m,"ParentSpace",None]===g,Lookup[m,"EuclideanNormFactor",None],
    v["Metric"]===g&&KeyExistsQ[m,"EuclideanNormFactor"],1,True,None];
  Element[dot,Reals]&&If[sign===None,True,sign dot>=0]
];
