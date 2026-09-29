(* Direct evaluation of single master integrals. Each actual third-party
   input is constructed once from the original family integral; None at this
   preparation boundary means an unsupported form, not an unsuccessfully
   executed job. Execution in bounded batches belongs to the master plan. *)
ClearAll[ibpSymbolicMasterInputs];

ibpSymbolicMasterInputs[problem_IBPReductionProblemIR,integrals_List,requirements_Association,
    execution_Association] := ibpWithFamilyIntegration[problem,And@@requirements["KinematicConditions"],
  Function[{coordinate,gram},Module[{inputs},
    inputs=Table[ibpFamilyIntegralInput[problem,integral,requirements,execution,coordinate,gram],
      {integral,integrals}];
    SelectFirst[inputs,FailureQ,inputs]]]];

ibpDefineMasterIntegralEvaluator["Symbolic",<|"Priority"->0,
  "Inputs"->ibpSymbolicMasterInputs,"Value"->ibpFamilyIntegralValue|>];
