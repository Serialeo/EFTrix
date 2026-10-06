(* Free parameters of native mathematical values and ordered integral binders. *)
ClearAll[analyticExpressionScalarSymbols,scalarAnalyticContext,mergeAnalyticContexts];
scalarAnalyticContext[] := <|"Parameters"->{},"Definitions"->{},"Conditions"->{},"BranchConventions"->{}|>;
analyticExpressionScalarSymbols[ScalarIntegral[variables_List,domains_List,body_,properties_Association]] := Module[
  {bound={},free={}},
  Do[free=Union[free,Complement[analyticExpressionScalarSymbols[domains[[i]]],bound]];
    AppendTo[bound,variables[[i]]],{i,Length[variables]}];
  Union[free,Complement[analyticExpressionScalarSymbols[{body,Lookup[properties,"ConvergenceConditions",{}]}],variables]]
];

analyticExpressionScalarSymbols[HoldPattern[Function[variables_,body_]]] :=
  Complement[analyticExpressionScalarSymbols[body],
    Cases[HoldComplete[variables], symbol_Symbol /;
      Context[Unevaluated[symbol]] =!= "System`" :> Unevaluated[symbol],
      {0,Infinity}]];
analyticExpressionScalarSymbols[HoldPattern[Function[body_]]] := analyticExpressionScalarSymbols[body];
analyticExpressionScalarSymbols[value_Symbol] := If[Context[value] === "System`", {}, {value}];
analyticExpressionScalarSymbols[value_Association] := Union@@(analyticExpressionScalarSymbols/@Values[value]);
analyticExpressionScalarSymbols[_?AtomQ] := {};
analyticExpressionScalarSymbols[value_] := Union@@(analyticExpressionScalarSymbols /@ (List@@value));

(* The merged conditions define the joint domain; a domain that exact logic
   proves empty is a mathematical outcome and is reported. *)
mergeAnalyticContexts[contexts_List] := Module[{merged,condition},
  merged=AssociationMap[DeleteDuplicates[Flatten[Lookup[contexts,#],1]]&,
    {"Parameters","Definitions","Conditions","BranchConventions"}];
  condition=analyticDomainCondition[merged["Conditions"]];
  If[!analyticDomainConsistentQ[Join[{condition},(First[#]==Last[#]&)/@merged["Definitions"]]],
    Return[Failure["InconsistentBareAnalyticDomain",
    <|"Conditions"->merged["Conditions"]|>]]];
  Append[merged,"Conditions"->analyticConditionList[condition]]
];
