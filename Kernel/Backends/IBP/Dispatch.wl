(* Select among explicitly configured capabilities by their actual input
   representations. Preparation does no external execution. Only None means
   incompatible; configuration, construction and execution errors propagate.
   List order breaks ties between overlapping compatible capabilities. *)
ClearAll[ibpBackendContext,ibpBackendPrepare,ibpCompileReductionJob,ibpRunReductionJob];
ibpBackendContext[backend_KiraBackend] := kiraBackendValidation[backend];
ibpBackendContext[backend_BladeBackend] := bladeBackendValidation[backend];
ibpBackendContext[backend_NeatIBPBackend] := neatIBPBackendValidation[backend];
ibpBackendContext[backends_List] := Module[{values},
  If[!MatchQ[backends,{(_KiraBackend|_BladeBackend|_NeatIBPBackend)..}],
    Return[Failure["FlatNonemptyIBPBackendCapabilitiesRequired",<||>]]];
  values=ibpBackendContext /@ backends;
  If[AnyTrue[values,FailureQ],SelectFirst[values,FailureQ],DeleteDuplicates[values]]
];
ibpBackendContext[backend_] := Failure["IBPBackendRequired",<|"Backend"->HoldForm[backend]|>];

ibpBackendPrepare[problem_IBPReductionProblemIR,backend_KiraBackend] := kiraReductionContext[problem,backend];
ibpBackendPrepare[problem_IBPReductionProblemIR,backend_BladeBackend] := bladeReductionContext[problem,backend];
ibpBackendPrepare[problem_IBPReductionProblemIR,backend_NeatIBPBackend] := neatIBPReductionContext[problem,backend];

ibpCompileReductionJob[workID_,problem_IBPReductionProblemIR,capabilities_] := Module[
  {validated=ibpBackendContext[capabilities],backends,context,head},
  If[FailureQ[validated],Return[validated]];
  backends=If[ListQ[validated],validated,{validated}];
  Do[
    context=ibpBackendPrepare[problem,backend];
    If[FailureQ[context],Return[context,Module]];
    If[context===None,Continue[]];
    head=Switch[Head[backend],KiraBackend,KiraReductionJob,
      BladeBackend,BladeReductionJob,NeatIBPBackend,NeatIBPReductionJob];
    Return[head[workID,context],Module],
    {backend,backends}];
  Failure["IBPBackendRepresentationRequired",<|"Problem"->problem|>]
];
ibpRunReductionJob[job_KiraReductionJob] := RunKiraReduction[job];
ibpRunReductionJob[job_BladeReductionJob] := RunBladeReduction[job];
ibpRunReductionJob[job_NeatIBPReductionJob] := RunNeatIBPReduction[job];
ibpRunReductionJob[job_] := Failure["IBPReductionJobRequired",<|"Job"->HoldForm[job]|>];
