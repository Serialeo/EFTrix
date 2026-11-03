(* Numerical comparison of ordered-expansion trees. A path records every
   Laurent coefficient and moving principal part. Missing coefficients of a
   completed sparse expansion are zero; unfinished values remain unfinished.
   A numerical coefficient carries the scale of its parts, the sum of the
   absolute values of the integrals it adds; accuracy is relative to it. *)
ClearAll[numericalExpansionCoefficients,numericalExpansionSum,numericalExpansionComparison,numericalCheckWork];

(* Add completed numerical trees in the same declared ordered limits.
   Distinct pole locations and orders remain distinct; absent sparse terms
   contribute zero. Error estimates combine as for independent integrals,
   scales add. *)
numericalExpansionSum[trees_List] := Module[{terms=DeleteCases[trees,0],first,poles},
  If[terms==={},Return[0]];
  If[Length[terms]===1,Return[First[terms]]];
  first=First[terms];
  Switch[Lookup[first,"Operation",None],
    "Laurent",Join[first,<|"Coefficients"->Map[numericalExpansionSum,Merge[Lookup[terms,"Coefficients"],Identity]]|>],
    "PrincipalParts",
      poles=GatherBy[Flatten[Lookup[terms,"Poles"],1],{#["Location"],#["Order"]}&];
      Join[first,<|"Poles"->(Join[First[#],<|"Residue"->numericalExpansionSum[Lookup[#,"Residue"]]|>]&/@poles),
        "Remainder"->numericalExpansionSum[Lookup[terms,"Remainder"]]|>],
    _,<|"Value"->Total[Lookup[terms,"Value"]],"Error"->Sqrt[Total[Lookup[terms,"Error"]^2]],
      "Scale"->Total[Lookup[terms,"Scale"]]|>]
];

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

numericalExpansionComparison[reference_Association,numeric_Association,tolerance_Association,accuracy_Association] :=
 Module[{rows,keys=Union[Keys[reference],Keys[numeric]]},
  rows=Map[Function[key,Module[{a=Lookup[reference,Key[key],0],
      n=Lookup[numeric,Key[key],<|"Value"->0,"Error"->0,"Scale"->0|>],difference,allowed},
    difference=Abs[n["Value"]-a];
    allowed=Max[tolerance["ErrorMultiplier"] n["Error"],tolerance["RelativeTolerance"] Max[Abs[a],n["Scale"]],
      tolerance["AbsoluteTolerance"]];
    <|"Coefficient"->key,"Reference"->a,"Value"->n["Value"],"Error"->n["Error"],"Scale"->n["Scale"],
      "AbsoluteDifference"->difference,"RelativeDifference"->If[TrueQ[a==0],Missing["ZeroReference"],difference/Abs[a]],
      "Tolerance"->allowed,"Passed"->TrueQ[difference<=allowed],
      "RequestedAccuracyMet"->TrueQ[n["Error"]<=accuracy["RelativeError"] n["Scale"]]|>]],keys];
  <|"Coefficients"->rows,"Passed"->AllTrue[rows,TrueQ[#["Passed"]]&],
    "Counts"-><|"Compared"->Length[rows],"Passed"->Count[Lookup[rows,"Passed"],True],
      "RequestedAccuracyMet"->Count[Lookup[rows,"RequestedAccuracyMet"],True]|>,
    "MaxRelativeDifference"->Max[Prepend[DeleteMissing[Lookup[rows,"RelativeDifference"]],0]],
    "MaxAbsoluteDifference"->Max[Prepend[Lookup[rows,"AbsoluteDifference"],0]]|>
];

(* Every operation returns a packet, including failures, so one item cannot
   stop independent items in the execution queue. No files are read here. *)
numericalCheckWork[packet_Association] := Module[{seconds,value,input=packet["Input"]},
  {seconds,value}=AbsoluteTiming[CheckAbort[TimeConstrained[
    Switch[packet["Kind"],
      "Numerical",EvaluatePySecDecIntegral[input["Tasks"],input["Limits"],input["Point"],input["Backend"]],
      "Reference",Module[{expression,tree,coefficients,words,values},
        expression=integralExpandFunctions[input["Expression"],input["Functions"]];
        If[!FreeQ[expression,_ScalarIntegral],Return[None,Module]];
        expression=(expression//.input["Definitions"])/.input["Point"];
        tree=orderedLimitExpansion[expression,input["Limits"]];
        If[FailureQ[tree],Return[tree,Module]];
        coefficients=numericalExpansionCoefficients[tree,False];
        words=Union@Cases[Values[coefficients],mplG[w_List,1]:>w,{0,Infinity}];
        values=If[words==={},{},psdGValues[words,input["Backend"]]];
        If[FailureQ[values],Return[values,Module]];
        coefficients=Block[{$MaxExtraPrecision=500},
          N[Expand[#],40]&/@(coefficients/.Thread[(mplG[#,1]&/@words)->values])];
        If[AllTrue[Values[coefficients],NumberQ],coefficients,
          Failure["NumericalReferenceIncomplete",<|"Coefficients"->coefficients|>]]],
      "Comparison",numericalExpansionComparison[Merge[input["Reference"],Total],
        Merge[numericalExpansionCoefficients[#["OrderedExpansion"],True]&/@input["Numerical"],
          <|"Value"->Total[Lookup[#,"Value"]],"Error"->Sqrt[Total[Lookup[#,"Error"]^2]],
            "Scale"->Total[Lookup[#,"Scale"]]|>&],input["Tolerance"],input["Accuracy"]]],
    packet["ItemTimeSeconds"],Failure["NumericalCheckItemTimedOut",<|"Seconds"->packet["ItemTimeSeconds"]|>]],
    Failure["NumericalCheckItemAborted",<||>]]];
  <|"Result"->value,"Seconds"->seconds|>
];
