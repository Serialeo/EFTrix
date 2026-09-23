(* Integration-by-parts evaluation of a full-dimensional integral over virtual
   loop momenta and reverse-unitarity cut momenta.  The integral is projected
   exactly onto polynomial families (Integration/IBP/FamilyProjection), each
   family is reduced by the IBP backend supplied in the request context, the
   masters are evaluated analytically, and the source value is reassembled
   with its external factor.  An integral without a polynomial-family
   projection is not of this form. *)

ClearAll[ibpReductionBackendContext, ibpReductionPrepare, ibpReductionEvaluate,
  ibpReductionMasterEvaluation];

DefineIntegralReduction["IBPReduction", <|
  "Structure" -> {<|"CoordinateKinds" -> {"Integration"}|>,
    <|"CoordinateKinds" -> {"CutIntegration"}|>,
    <|"CoordinateKinds" -> {"CutIntegration", "Integration"}|>},
  "Context" -> <|"IBPBackend" -> ibpReductionBackendContext|>,
  "Priority" -> 50,
  "Prepare" -> ibpReductionPrepare,
  "Evaluate" -> ibpReductionEvaluate
|>];

ibpReductionBackendContext[backend_KiraBackend] := kiraBackendValidation[backend];
ibpReductionBackendContext[backend_] :=
  Failure["IBPBackendRequired", <|"Backend" -> HoldForm[backend]|>];

ibpReductionPrepare[input_Association, context_Association] := Module[{projection},
  projection = ibpFamilyProjection[input];
  If[FailureQ[projection], Return[None]];
  If[! KeyExistsQ[context, "IBPBackend"], Return[Failure["IBPBackendRequired", <||>]]];
  <|"Projection" -> projection, "Backend" -> context["IBPBackend"],
    "Assumptions" -> input["Assumptions"]|>
];

ibpReductionMasterEvaluation[problem_IBPReductionProblemIR, master_IBPIntegralIR,
    assumptions_] :=
  EvaluateOneLoopEulerIntegral[problem, master, <|
    "Normalization" -> "MinkowskiDMeasure",
    "KinematicAssumptions" -> Flatten[{assumptions} /. And -> List]|>];

ibpReductionEvaluate[prepared_Association] := Module[
  {problems, reductions, evaluations, failure, source},
  problems = IBPFamilyProjectionProblems[prepared["Projection"]];
  reductions = Map[
    Function[problem, With[{job = CompileKiraReductionJob[
        StringRiffle[ToString /@ Flatten[{problem[[1]]}], "-"], problem, prepared["Backend"]]},
      If[FailureQ[job], job, RunKiraReduction[job]]]],
    problems];
  failure = SelectFirst[reductions, FailureQ, None];
  If[failure =!= None, Return[failure]];
  evaluations = Flatten@MapThread[
    Function[{problem, reduction},
      ibpReductionMasterEvaluation[problem, #, prepared["Assumptions"]] & /@
        reduction[[2, "Masters"]]],
    {problems, reductions}];
  failure = SelectFirst[evaluations, FailureQ, None];
  If[failure =!= None, Return[failure]];
  source = AssembleIBPSourceEvaluation[prepared["Projection"], reductions, evaluations];
  If[FailureQ[source], source,
    IntegralReductionValue[canonicalizeIR[source[[2, "SourceIntegratedExpression"]]]]]
];
