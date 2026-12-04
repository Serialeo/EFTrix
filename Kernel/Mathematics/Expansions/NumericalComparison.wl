(* Coefficients of ordered-expansion trees and their comparison. A path records
   every Laurent coefficient and moving principal part. Missing coefficients
   of a completed sparse expansion are zero. A numerical coefficient carries
   the scale of its parts, the sum of the absolute values of the integrals it
   adds; accuracy is relative to it. *)
ClearAll[numericalExpansionCoefficients,numericalExpansionTotal,numericalAnalyticCoefficients,
  numericalExpansionComparison];

numericalExpansionCoefficients[tree_,numeric_] := Module[{coefficients=<||>,walk,add},
  add[path_,value_] := If[numeric,
    With[{old=Lookup[coefficients,Key[path],<|"Value"->0,"Error"->0,"Scale"->0|>]},
      AssociateTo[coefficients,path-><|"Value"->old["Value"]+value["Value"],
        "Error"->Sqrt[old["Error"]^2+value["Error"]^2],"Scale"->old["Scale"]+value["Scale"]|>]],
    AssociateTo[coefficients,path->(Lookup[coefficients,Key[path],0]+value)]];
  walk[node_,path_] := Which[
    AssociationQ[node] && Lookup[node,"Operation",None]==="Laurent",
      KeyValueMap[walk[#2,Append[path,{"Laurent",node["Variable"],node["Point"],#1}]]&,node["Coefficients"]],
    AssociationQ[node] && Lookup[node,"Operation",None]==="PrincipalParts",
      Scan[walk[#["Residue"],Append[path,{"PrincipalPart",node["Parameter"],Expand[#["Location"]],#["Order"]}]]&,node["Poles"]];
      walk[node["Remainder"],Append[path,{"Remainder",node["Parameter"],Expand[node["Point"]]}]],
    node===0,Null,
    True,add[path,node]];
  walk[tree,{}];coefficients
];

(* The coefficients of the sum of numerical trees in the same ordered limits:
   values add, error estimates combine as for independent integrals, scales
   add. *)
numericalExpansionTotal[trees_List] := Merge[numericalExpansionCoefficients[#,True]&/@trees,
  <|"Value"->Total[Lookup[#,"Value"]],"Error"->Sqrt[Total[Lookup[#,"Error"]^2]],"Scale"->Total[Lookup[#,"Scale"]]|>&];

(* The coefficients of an analytic ordered expansion at a numerical point:
   the definitions and the point are substituted, the multiple
   polylogarithms are evaluated by ginsh, every coefficient to 40 digits. *)
numericalAnalyticCoefficients[tree_,definitions_List,point_List,backend_Association] := Module[{coefficients,words,values},
  coefficients=(numericalExpansionCoefficients[tree,False]//.definitions)/.point;
  words=Union@Cases[Values[coefficients],mplG[w_List,1]:>w,{0,Infinity}];
  values=If[words==={},{},psdGValues[words,backend]];
  If[FailureQ[values],Return[values]];
  (* A coefficient that is zero without being written as 0 never reaches the
     precision; its value is a zero of its accuracy. *)
  coefficients=Block[{$MaxExtraPrecision=500},
    Quiet[N[Expand[#],40]&/@(coefficients/.Thread[(mplG[#,1]&/@words)->values]),{N::meprec,General::stop}]];
  If[AllTrue[Values[coefficients],NumberQ],coefficients,
    Failure["AnalyticCoefficientsNotNumerical",<|"Coefficients"->coefficients|>]]
];

(* One row per coefficient path of either side: the analytic value a and the
   numerical value n with its error estimate and scale. A row agrees when
   |n - a| <= max(ErrorMultiplier error, RelativeTolerance max(|a|, scale),
   AbsoluteTolerance). *)
numericalExpansionComparison[analytic_Association,numeric_Association,tolerance_Association] :=
 Module[{rows,keys=Union[Keys[analytic],Keys[numeric]]},
  rows=Map[Function[key,Module[{a=Lookup[analytic,Key[key],0],
      n=Lookup[numeric,Key[key],<|"Value"->0,"Error"->0,"Scale"->0|>],difference,allowed},
    difference=Abs[n["Value"]-a];
    allowed=Max[tolerance["ErrorMultiplier"] n["Error"],tolerance["RelativeTolerance"] Max[Abs[a],n["Scale"]],
      tolerance["AbsoluteTolerance"]];
    <|"Coefficient"->key,"Analytic"->a,"Numerical"->n["Value"],"Error"->n["Error"],"Scale"->n["Scale"],
      "AbsoluteDifference"->difference,"RelativeDifference"->If[TrueQ[a==0],Missing["ZeroAnalyticValue"],difference/Abs[a]],
      "Tolerance"->allowed,"Passed"->TrueQ[difference<=allowed]|>]],keys];
  <|"Coefficients"->rows,"Passed"->AllTrue[rows,TrueQ[#["Passed"]]&],
    "Counts"-><|"Compared"->Length[rows],"Passed"->Count[Lookup[rows,"Passed"],True]|>,
    "MaxRelativeDifference"->Max[Prepend[DeleteMissing[Lookup[rows,"RelativeDifference"]],0]],
    "MaxAbsoluteDifference"->Max[Prepend[Lookup[rows,"AbsoluteDifference"],0]]|>
];
