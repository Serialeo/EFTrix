(* Analytic context of completed integral evaluations. Source/evaluation
   chains are consumed transiently by the final collection assembler and are
   discarded once the compact BareMatrixElementIR is built. *)

ClearAll[analyticExpressionScalarSymbols,
  bareEvaluationFailure,bareEvaluationSourceBinding,bareAnalyticContext,
  bareMergeAnalyticContexts];

(* Mathematical semantics survive evaluation; source objects and transient calculation records
   do not. Initial convergence strips belong to the derivation, not to the
   physical parameter domain after meromorphic continuation. *)
bareAnalyticContext[tasks_List,definitions_List,conditions_List,branches_List,
    extraParameters_List] := <|
  "Parameters"->DeleteDuplicates@Join[
    Cases[(#[[2,"Parameters","Declarations"]]&)/@tasks,
      p:(_IRScalarParameter|_IRExternalVector):>p,Infinity],extraParameters],
  "Definitions"->DeleteDuplicates[definitions],
  "Conditions"->DeleteCases[DeleteDuplicates[conditions],True],
  "BranchConventions"->DeleteDuplicates[branches]|>;

(* Read scalar dependencies from mathematical operands, never from names or
   declaration metadata. Context parameters bind symbolic coefficients. *)
analyticExpressionScalarSymbols[IRScalarParameter[_,data_Association]] :=
  analyticExpressionScalarSymbols[data["Expression"]];
analyticExpressionScalarSymbols[_IRMomentum | _IRExternalVector | _IRAlgebraSpace | _IRIndex |
    _IRLightConeDirection | _IRPolePrescription] := {};
analyticExpressionScalarSymbols[IRTensor[_,_List,arguments_List,data_Association]] :=
  Union[Flatten[analyticExpressionScalarSymbols /@ arguments],
    If[KeyExistsQ[data,"Definition"],analyticExpressionScalarSymbols[data["Definition"]],{}]];
analyticExpressionScalarSymbols[IRNCProduct[_,values_List]] := Union@@(analyticExpressionScalarSymbols/@values);
analyticExpressionScalarSymbols[IRTrace[_,body_] | IRMatrixElement[_,_List,body_]] := analyticExpressionScalarSymbols[body];
analyticExpressionScalarSymbols[
    IRDeclaredIntegral[variables_List,domains_List,integrand_,properties_Association]] := Module[
  {bound={},free={}},
  Do[free=Union[free,Complement[analyticExpressionScalarSymbols[domains[[i]]],bound]];
    AppendTo[bound,variables[[i]]],{i,Length[variables]}];
  Union[free,Complement[analyticExpressionScalarSymbols[{integrand,
    Lookup[properties,"VariableDimensions",{}],Lookup[properties,"ConvergenceConditions",{}]}],variables]]
];

analyticExpressionScalarSymbols[HoldPattern[Function[variables_,body_]]] :=
  Complement[analyticExpressionScalarSymbols[body],
    Cases[HoldComplete[variables], symbol_Symbol /;
      Context[Unevaluated[symbol]] =!= "System`" :> Unevaluated[symbol],
      {0,Infinity}]];
analyticExpressionScalarSymbols[HoldPattern[Function[body_]]] := analyticExpressionScalarSymbols[body];
analyticExpressionScalarSymbols[value_Symbol] := If[Context[value] === "System`", {}, {value}];
analyticExpressionScalarSymbols[_?AtomQ] := {};
analyticExpressionScalarSymbols[value_] := Union@@(analyticExpressionScalarSymbols /@ (List@@value));

(* The merged conditions define the joint domain; a domain that exact logic
   proves empty is a mathematical outcome and is reported. *)
bareMergeAnalyticContexts[contexts_List] := Module[{merged,condition},
  merged=AssociationMap[DeleteDuplicates[Flatten[Lookup[contexts,#],1]]&,
    {"Parameters","Definitions","Conditions","BranchConventions"}];
  condition=analyticDomainCondition[merged["Conditions"]];
  If[!analyticDomainConsistentQ[Join[{condition},(First[#]==Last[#]&)/@merged["Definitions"]]],
    Return[bareEvaluationFailure["InconsistentBareAnalyticDomain",
    <|"Conditions"->merged["Conditions"]|>]]];
  Append[merged,"Conditions"->analyticConditionList[condition]]
];

(* A source binding names the input task of a result; it is not a stored
   source tree. The evaluator computes the result. *)
bareEvaluationSourceBinding[task_IntegralTaskIR] := <|"ID"->task[[1]]|>;

bareEvaluationFailure[tag_, data_Association : <||>] := Failure[tag, data];
