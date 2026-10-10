(* The configured IBP capability and its actual input representation.
   Preparation does no external execution. Only None means incompatible;
   configuration, construction and execution errors propagate. *)
ClearAll[ibpBackendAcceptsQ,ibpBackendContext,ibpCompileReductionJob,ibpRunReductionJob];
ibpBackendContext[backend_KiraBackend] := kiraBackendValidation[backend];
ibpBackendContext[backend_] := Failure["IBPBackendRequired",<|"Backend"->HoldForm[backend]|>];

ibpBackendAcceptsQ[problem_?(RecordQ["IBPProblem"]),_KiraBackend] := kiraReductionInput[problem] =!= None;

ibpCompileReductionJob[workID_,problem_?(RecordQ["IBPProblem"]),backend_KiraBackend] := With[
  {context=kiraReductionContext[problem,backend]},
  Which[FailureQ[context],context,
    context===None,Failure["IBPBackendRepresentationRequired",<|"Problem"->problem|>],
    True,KiraReductionJob[workID,context]]];
ibpRunReductionJob[job_KiraReductionJob] := RunKiraReduction[job];
