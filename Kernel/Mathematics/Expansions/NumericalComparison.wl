(* Numerical comparison of ordered-expansion trees. A path records every
   Laurent coefficient and moving principal part. Missing coefficients of a
   completed sparse expansion are zero; unfinished values remain unfinished. *)
ClearAll[numericalExpansionCoefficients,numericalExpansionComparison,numericalCheckWork];

numericalExpansionCoefficients[tree_,numeric_] := Module[{coefficients=<||>,walk,add},
  add[path_,value_] := If[numeric,
    With[{old=Lookup[coefficients,Key[path],<|"Value"->0,"Error"->0|>]},
      AssociateTo[coefficients,path-><|"Value"->old["Value"]+value["Value"],
        "Error"->Sqrt[old["Error"]^2+value["Error"]^2]|>]],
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
  rows=Map[Function[key,Module[{a=Lookup[reference,Key[key],0],n=Lookup[numeric,Key[key],<|"Value"->0,"Error"->0|>],
      difference,allowed,rounding},
    difference=Abs[n["Value"]-a];
    allowed=Max[tolerance["ErrorMultiplier"] n["Error"],tolerance["RelativeTolerance"] Abs[a],tolerance["AbsoluteTolerance"]];
    rounding=10^-14 Max[1,Abs[a]];
    <|"Coefficient"->key,"Reference"->a,"Value"->n["Value"],"Error"->n["Error"],
      "AbsoluteDifference"->difference,"RelativeDifference"->If[TrueQ[a==0],Missing["ZeroReference"],difference/Abs[a]],
      "Tolerance"->allowed,"Passed"->TrueQ[difference<=allowed],
      "RequestedAccuracyMet"->TrueQ[n["Error"]<=Max[accuracy["RelativeError"] Abs[n["Value"]],accuracy["AbsoluteError"]]],
      "WithinFiveEstimatedErrors"->TrueQ[difference<=5 n["Error"]],
      "WithinFiveErrorsWithRoundingAllowance"->TrueQ[difference<=5 n["Error"]+rounding]|>]],keys];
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
      "Reference",Module[{expression,tree,coefficients},
        expression=integralExpandFunctions[input["Expression"],input["Functions"]];
        If[!FreeQ[expression,_ScalarIntegral],Return[None,Module]];
        expression=(expression//.input["Definitions"])/.input["Point"];
        tree=orderedLimitExpansion[expression,input["Limits"]];
        If[FailureQ[tree],Return[tree,Module]];
        coefficients=Block[{$MaxExtraPrecision=500},
          N[Expand[#],40]&/@numericalExpansionCoefficients[tree,False]];
        If[AllTrue[Values[coefficients],NumberQ],coefficients,
          Failure["NumericalReferenceIncomplete",<|"Coefficients"->coefficients|>]]],
      "Comparison",numericalExpansionComparison[input["Reference"],
        numericalExpansionCoefficients[input["Numerical"]["OrderedExpansion"],True],input["Tolerance"],input["Accuracy"]]],
    packet["ItemTimeSeconds"],Failure["NumericalCheckItemTimedOut",<|"Seconds"->packet["ItemTimeSeconds"]|>]],
    Failure["NumericalCheckItemAborted",<||>]]];
  <|"Result"->value,"Seconds"->seconds|>
];
