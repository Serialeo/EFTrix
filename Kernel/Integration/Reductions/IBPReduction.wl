(* Integration-by-parts evaluation of a full-dimensional integral over virtual
   loop momenta and reverse-unitarity cut momenta.  The integral is projected
   exactly onto polynomial families (Integration/IBP/FamilyProjection), each
   family is reduced by Kira, its master differential equations are reduced
   in the same family and sent to Libra, and analytic boundary values are
   needed before the source can be reassembled.  An integral without a polynomial-family
   projection is not of this form. *)

ClearAll[ibpReductionBackendContext, ibpReductionDifferentialBackendContext,
  ibpReductionPrepare, ibpReductionEvaluate, ibpReductionMasterEvaluations];

DefineIntegralReduction["IBPReduction", <|
  "Structure" -> (<|"CoordinateKinds" -> #|> & /@ {{"Integration"}, {"CutIntegration"},
    {"CutIntegration", "Integration"}, {"Integration", "Outer"}, {"CutIntegration", "Outer"},
    {"CutIntegration", "Integration", "Outer"}}),
  "Context" -> <|"IBPBackend" -> ibpReductionBackendContext,
    "DifferentialBackend" -> ibpReductionDifferentialBackendContext|>,
  "Priority" -> 50,
  "Prepare" -> ibpReductionPrepare,
  "Evaluate" -> ibpReductionEvaluate
|>];

ibpReductionBackendContext[backend_KiraBackend] := kiraBackendValidation[backend];
ibpReductionBackendContext[backend_] :=
  Failure["IBPBackendRequired", <|"Backend" -> HoldForm[backend]|>];
ibpReductionDifferentialBackendContext[backend_LibraBackend] :=
  libraBackendValidation[backend];
ibpReductionDifferentialBackendContext[backend_] :=
  Failure["DifferentialBackendRequired", <|"Backend" -> HoldForm[backend]|>];

ibpReductionPrepare[input_Association, context_Association] := Module[{projection},
  projection = ibpFamilyProjection[input];
  If[FailureQ[projection], Return[None]];
  If[! KeyExistsQ[context, "IBPBackend"], Return[Failure["IBPBackendRequired", <||>]]];
  If[! KeyExistsQ[context, "DifferentialBackend"],
    Return[Failure["DifferentialBackendRequired", <||>]]];
  <|"Projection" -> projection, "Backend" -> context["IBPBackend"],
    "DifferentialBackend" -> context["DifferentialBackend"], "Input" -> input|>
];

ibpReductionMasterEvaluations[problem_IBPReductionProblemIR,
    reduction_IBPReductionResultIR, ibpBackend_KiraBackend,
    differentialBackend_LibraBackend] := Module[
  {masters, invariants, differentialSystem, epsilonSystem},
  masters = reduction[[2, "Masters"]];
  If[masters === {}, Return[{}]];
  invariants = Select[Keys[Lookup[problem[[2]], "KinematicInvariantDimensions", <||>]],
    MemberQ[problem[[2, "Parameters"]], #] &];
  If[invariants === {},
    Return[Failure["MasterKinematicInvariantsRequired", <|
      "Family" -> problem[[2, "Family"]]|>]]];
  differentialSystem = ibpFamilyDifferentialSystem[problem, masters,
    invariants, ibpBackend];
  If[FailureQ[differentialSystem], Return[differentialSystem]];
  epsilonSystem = RunLibraDifferentialSystem[differentialSystem, differentialBackend];
  If[FailureQ[epsilonSystem], Return[epsilonSystem]];
  Failure["AnalyticMasterBoundaryRequired", <|
    "Family" -> problem[[2, "Family"]], "SourceMasters" -> masters,
    "ClosedMasters" -> epsilonSystem["Masters"],
    "Invariants" -> epsilonSystem["Invariants"]|>]
];

ibpReductionEvaluate[prepared_Association] := Module[
  {problems, reductions, evaluations, failure, source, outer},
  problems = IBPFamilyProjectionProblems[prepared["Projection"]];
  reductions = Map[
    Function[problem, With[{job = CompileKiraReductionJob[
        StringRiffle[ToString /@ Flatten[{problem[[1]]}], "-"], problem, prepared["Backend"]]},
      If[FailureQ[job], job, RunKiraReduction[job]]]],
    problems];
  failure = SelectFirst[reductions, FailureQ, None];
  If[failure =!= None, Return[failure]];
  evaluations = MapThread[
    ibpReductionMasterEvaluations[#1, #2, prepared["Backend"],
      prepared["DifferentialBackend"]] &, {problems, reductions}];
  failure = SelectFirst[evaluations, FailureQ, None];
  If[failure =!= None, Return[failure]];
  evaluations = Flatten[evaluations, 1];
  source = AssembleIBPSourceEvaluation[prepared["Projection"], reductions, evaluations];
  If[FailureQ[source], Return[source]];
  outer = Select[prepared["Input"]["Integration"]["Variables"], #["Role"] === "Outer" &];
  (* With outer momenta only the family integration is done: the remainder is
     the outer integral of the evaluated family times the external factor. *)
  If[outer === {},
    IntegralReductionValue[canonicalizeIR[source[[2, "SourceIntegratedExpression"]]]],
    IntegralReductionRemainder[Join[prepared["Input"], <|
      "Expression" -> canonicalizeIR[source[[2, "SourceIntegratedExpression"]]],
      "Integration" -> Join[prepared["Input"]["Integration"], <|"Variables" -> outer|>]|>]]]
];
