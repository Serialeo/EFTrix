ClearAll[ibpMapKnownEvaluations];

(* Existing completed functions are values, not new integration jobs. Only
   basis members already determined by these equations become new values. *)
ibpMapKnownEvaluations[problem_IBPReductionProblemIR,reduction_IBPReductionResultIR,
    evaluations_List,requirements_Association] := Module[
  {masters=reduction[[2,"Masters"]],known,index,eqs,vars,solution,values={},expr,conditions,domain,master,value},
  If[evaluations==={},Return[{}]];
  known=DeleteDuplicatesBy[evaluations,#[[2,"Integral"]]&];
  If[ContainsAll[reduction[[2,"Masters"]],ibpMasterEvaluationIntegral/@known],
    Return[Map[Function[value,FamilyIntegralEvaluationIR[{problem[[1]],value[[2,"Integral"]]},
      Join[value[[2]],<|"ProblemID"->problem[[1]]|>]]],
      Select[known,MemberQ[masters,#[[2,"Integral"]]]&]]]];
  index=Association@Join[Thread[reduction[[2,"Masters"]]->reduction[[2,"Masters"]]],reduction[[2,"Results"]]];
  vars=Table[Unique["EFTrix`Private`knownMaster$",{Temporary}],Length[reduction[[2,"Masters"]]]];
  eqs=Table[(Lookup[index,value[[2,"Integral"]],value[[2,"Integral"]]]/.
    Thread[reduction[[2,"Masters"]]->vars])==value[[2,"Expression"]],{value,known}];
  solution=Quiet@Solve[eqs,vars];If[!MatchQ[solution,{{___Rule}}],Return[{}]];
  conditions=DeleteDuplicates@Flatten[#[[2,"KinematicConditions"]]&/@known,1];
  domain=And@@(#[[2,"ConvergenceDomain"]]&/@known);
  Do[expr=(master/.Thread[reduction[[2,"Masters"]]->vars])/.First[solution];
    If[!FreeQ[expr,Alternatives@@vars] || !completedFamilyIntegralExpressionQ[expr],Continue[]];
    AppendTo[values,FamilyIntegralEvaluationIR[{problem[[1]],master},<|
      "ProblemID"->problem[[1]],"Integral"->master,
      "Expression"->expr,"Normalization"->requirements["Normalization"],
      "KinematicConditions"->DeleteDuplicates@Join[requirements["KinematicConditions"],conditions],
      "ConvergenceDomain"->domain,"AnalyticContinuation"->
        "ExactLinearCombinationOfTheDeclaredAnalyticFamilies"|>]],{master,masters}];values
];
