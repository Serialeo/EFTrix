(* A closed differential basis is one operation, not one operation per master.
   Admission requires a joint supported-family domain and a zero-free affine
   path to an integral-defined boundary. No interior answer can bypass it.
   The plan inspects these mathematical charts only; the IBP derivative
   reduction, boundary values and exact solution run in Execute. *)
ClearAll[ibpDifferentialMasterPlan,ibpDifferentialMasterExecute];
ibpDifferentialMasterPlan[problem_IBPReductionProblemIR,reduction_IBPReductionResultIR,
    known_List,requirements_Association,execution_Association] := ibpWithPositiveCutGeometry[problem,
  Function[coordinates,ibpPrepareAutomaticDifferentialSystem[problem,reduction,requirements,execution,coordinates]]];

ibpDifferentialMasterExecute[problem_IBPReductionProblemIR,reduction_IBPReductionResultIR,
    known_List,requirements_Association,execution_Association,prepared_Association] := ibpWithPositiveCutGeometry[problem,Function[coordinates,Module[
  {solution,remaining,normalization,position,result,value,condition},
  solution=ibpSolveAutomaticDifferentialSystem[problem,reduction,known,requirements,execution,prepared,coordinates];
  If[FailureQ[solution],Return[solution]];
  If[solution===None,Return[{}]];
  remaining=Select[ibpRequiredMasters[problem,reduction],!MemberQ[ibpMasterEvaluationIntegral/@known,#]&];
  normalization=If[requirements["Normalization"]==="MinkowskiDMeasure",1,
    (I Pi^(problem[[2,"Dimension"]]/2))^-Length[problem[[2,"LoopMomenta"]]]];
  Table[
    position=First@FirstPosition[solution["Masters"],master];
    If[solution["Values"][[position]]===None,Nothing,
    {value,condition}=analyticConditionalData[solution["Values"][[position]]];
    condition=analyticDomainCondition[condition];
    result=FamilyIntegralEvaluationIR[{problem[[1]],master},<|
      "ProblemID"->problem[[1]],"Integral"->master,
      "Expression"->IRProduct[{IRScalar[normalization value],solution["Support"][[position]]}],
      "Normalization"->requirements["Normalization"],"KinematicConditions"->DeleteDuplicates@Join[requirements["KinematicConditions"],analyticConditionList[condition]],
      "ConvergenceDomain"->solution["ConvergenceDomain"],
      "AnalyticContinuation"->"JointMeromorphicContinuationOfTheSupportedConeFamilyFromAUniformZeroFreeParameterBoundary"|>];
    result],
    {master,remaining}]
]]];
ibpDefineMasterEvaluator["Differential",<|"Priority"->-10,
  "Plan"->ibpDifferentialMasterPlan,"Execute"->ibpDifferentialMasterExecute|>];
