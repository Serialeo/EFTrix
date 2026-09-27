(* A direct-integral capability has the same whole-basis interface as a DE.
   Construct each actual third-party input once. None at this preparation
   boundary means an unsupported form, not an unsuccessfully executed job. *)
ClearAll[ibpSymbolicMasterCandidate];


ibpSymbolicMasterCandidate[problem_IBPReductionProblemIR,reduction_IBPReductionResultIR,
    known_List,requirements_Association,execution_Association] := ibpWithFamilyIntegration[problem,And@@requirements["KinematicConditions"],Function[{coordinate,gram},Module[
  {remaining,values={},value,input,inputs={},prepared={},integrals={},result,raw,partial,failure=None,knownIntegrals},
  knownIntegrals=ibpMasterEvaluationIntegral/@known;
  remaining=Select[ibpRequiredMasters[problem,reduction],!MemberQ[knownIntegrals,#]&];
  Do[
    input=ibpFamilyIntegralInput[problem,master,requirements,execution,coordinate,gram];
    If[FailureQ[input],Return[input,Module]];
    If[input===None,Continue[]];
    AppendTo[inputs,input["Input"]];AppendTo[prepared,KeyDrop[input,{"Input","Backend"}]];
    AppendTo[integrals,master],{master,remaining}];
  If[inputs==={},Return[None]];
  input=.;
  result=wolframAnalyticBatch[inputs,execution["AnalyticBackend"]];
  If[FailureQ[result],
    failure=result;
    partial=FirstCase[result,Failure["AnalyticBatchFailed",d_Association]:>d,None,{0,Infinity}];
    raw=If[AssociationQ[partial] && IntegerQ[Lookup[partial,"Index",None]] &&
        1<=partial["Index"]<=Length[inputs] && ListQ[Lookup[partial,"Values",None]] &&
        Length[partial["Values"]]===partial["Index"]-1,partial["Values"],{}],raw=result];
  Do[
    value=If[FailureQ[failure],wolframAnalyticResult[inputs[[i]],raw[[i]]],raw[[i]]];
    If[!FailureQ[value],value=ibpFamilyIntegralValue[problem,integrals[[i]],requirements,prepared[[i]],value]];
    If[FailureQ[value],failure=value;Break[]];
    If[value=!=None,AppendTo[values,value]],{i,Length[raw]}];
  If[FailureQ[failure],Failure["IBPMasterEvaluationFailed",<|
    "Cause"->failure,"Evaluations"->Join[known,values]|>],values]
]]];
ibpDefineMasterEvaluator["Symbolic",<|"Priority"->0,"Evaluate"->ibpSymbolicMasterCandidate|>];
