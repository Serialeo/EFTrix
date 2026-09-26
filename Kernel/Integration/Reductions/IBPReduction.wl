(* Integration-by-parts evaluation of a full-dimensional integral over virtual
   loop momenta and reverse-unitarity cut momenta. The integral is projected
   exactly onto polynomial families, each family is reduced by Kira, and the
   resulting masters enter the structure-driven analytic evaluator registry.
   Complete values are reassembled immediately; unsupported masters remain an
   exact source-level mathematical remainder. *)

ClearAll[
  ibpReductionBackendContext,
  ibpReductionPrepare,
  ibpReductionKinematicConditions,
  ibpReductionCommonInvariants,
  ibpReductionPrepareCollection,
  ibpReductionEvaluateFamily,
  ibpReductionResultForProblem,
  ibpReductionMapMasters,
  ibpReductionAssembleCollection,
  ibpReductionEvaluate
];

DefineIntegralReduction["IBPReduction", <|
  "Structure" -> (<|"CoordinateKinds" -> #|> & /@ {{"Integration"}, {"CutIntegration"},
    {"CutIntegration", "Integration"}, {"Integration", "Outer"}, {"CutIntegration", "Outer"},
    {"CutIntegration", "Integration", "Outer"}}),
  "Context" -> <|"IBPBackend" -> ibpReductionBackendContext|>,
  "Priority" -> 50,
  "Prepare" -> ibpReductionPrepare,
  "Evaluate" -> ibpReductionEvaluate,
  "Collection" -> <|
    "Prepare" -> ibpReductionPrepareCollection,
    "Evaluate" -> ibpReductionEvaluateFamily,
    "Assemble" -> ibpReductionAssembleCollection
  |>
|>];

ibpReductionBackendContext[backend_KiraBackend] := kiraBackendValidation[backend];
ibpReductionBackendContext[backend_] :=
  Failure["IBPBackendRequired", <|"Backend" -> HoldForm[backend]|>];

ibpReductionPrepare[input_Association, context_Association] := Module[{projection},
  projection = ibpFamilyProjection[input];
  If[FailureQ[projection], Return[projection]];
  If[! KeyExistsQ[context, "IBPBackend"], Return[Failure["IBPBackendRequired", <||>]]];
  <|
    "Projection" -> projection,
    "Backend" -> context["IBPBackend"],
    "Execution" -> KeyTake[context, {"IBPBackend", "AnalyticBackend"}],
    "Input" -> input
  |>
];

ibpReductionKinematicConditions[
  input_Association,
  problem_IBPReductionProblemIR
] := Module[{conditions, invalid, permitted},
  conditions = DeleteDuplicates@Join[
    ibpSourceEvaluationConditionList[Lookup[input, "Assumptions", True]],
    Lookup[Lookup[input, "AnalyticContext", <||>], "Conditions", {}]
  ];
  invalid = Select[conditions, ! analyticConditionStructureQ[#] &];
  If[invalid =!= {},
    Return[Failure[
      "InvalidIBPMasterSourceConditions",
      <|"Conditions" -> HoldForm[invalid]|>
    ], Module]
  ];
  permitted = Union[
    problem[[2, "Parameters"]],
    analyticExpressionScalarSymbols[problem[[2, "Dimension"]]]
  ];
  Select[
    conditions,
    ContainsAll[permitted, analyticExpressionScalarSymbols[#]] &
  ]
];

(* Admission has already projected each source. Classify those projections,
   retaining the original inputs only for conditions and source reconstruction.
   Collection data is local to this request, not a new stage format. *)
ibpReductionCommonInvariants[projections_List] := Module[
  {symbols = <||>, substitutions, mapped},
  substitutions = Map[Function[projection,
    Map[Function[invariant, Module[{symbol = First[invariant], expression = Last[invariant]},
      If[TrueQ[Lookup[expression[[1, 2]], "Symmetric", False]],
        expression = IRScalarProduct[expression[[1]], Sequence @@ Sort[{expression[[2]], expression[[3]]}]]];
      (* Different workers can generate the same local symbol for different
         invariants. Allocate request-local symbols by definition, never name. *)
      If[!KeyExistsQ[symbols, expression],
        AssociateTo[symbols, expression -> Unique["EFTrix`Private`ibpi$"]]];
      symbol -> symbols[expression]
    ]], projection[[2, "OuterInvariants"]]]
  ], projections];
  mapped = MapThread[Function[{projection, rules}, Module[{result = projection /. rules},
    (* ReplaceAll acts on association values; invariant dimensions use the
       invariant symbols as keys and therefore require an explicit key map. *)
    result[[2, "Problems"]] = Map[Function[problem,
      If[KeyExistsQ[problem[[2]], "KinematicInvariantDimensions"],
        IBPReductionProblemIR[problem[[1]], Append[problem[[2]],
          "KinematicInvariantDimensions" -> Association[
            Normal[problem[[2, "KinematicInvariantDimensions"]]] /. rules]]], problem]
    ], result[[2, "Problems"]]];
    result
  ]], {projections, substitutions}];
  <|"Projections" -> mapped,
    "ForwardRules" -> substitutions,
    "InverseRules" -> (Reverse /@ # & /@ substitutions)|>
];

ibpReductionPrepareCollection[prepared_List] := Module[
  {inventory, classes, inputs, requirements, distinct, groups, members, source,
   problem, conditions, rules, masterProblems, targets, failure, invariants},
  invariants = ibpReductionCommonInvariants[Lookup[prepared, "Projection"]];
  inventory = BuildIBPFamilyInventory[invariants["Projections"]];
  If[FailureQ[inventory], Return[inventory]];
  If[inventory[[2, "FailureRecords"]] =!= {} ||
      inventory[[2, "UnclassifiedProblems"]] =!= {},
    Return[Failure["IBPCollectionClassificationFailed", KeyTake[inventory[[2]],
      {"FailureRecords", "UnclassifiedProblems"}]]]];
  classes = inventory[[2, "Classes"]];
  inputs = Table[
    members = classes[[i, "Members"]];
    problem = classes[[i, "MergedProblem"]];
    requirements = Map[Function[member, Module[{},
      source = prepared[[member["InputIndex"]]];
      conditions = ibpReductionKinematicConditions[source["Input"],
        source["Projection"][[2, "Problems", member["ProjectionProblemIndex"]]]];
      If[FailureQ[conditions], Return[conditions]];
      rules = Join[member["MappingToRepresentative"]["LoopMomentumRules"],
        member["MappingToRepresentative"]["ExternalMomentumRules"]];
      ibpMasterEvaluationRequirements[problem, <|
        "Normalization" -> source["Projection"][[2, "FamilyMeasure"]],
        "KinematicConditions" -> Sort[ibpSourceEvaluationConditionList[
          conditions /. invariants["ForwardRules"][[member["InputIndex"]]] /. rules]]|>]
    ]], members];
    failure = SelectFirst[requirements, FailureQ, None];
    If[FailureQ[failure], Return[failure, Module]];
    requirements = Map[Append[#, "KinematicConditions" ->
        Sort[ibpSourceEvaluationConditionList[#["KinematicConditions"]]]] &, requirements];
    distinct = DeleteDuplicates[requirements];
    groups = (First@FirstPosition[distinct, #, None, {1}] &) /@ requirements;
    classes[[i]] = Append[classes[[i]], "RequirementIndices" -> groups];
    (* A condition group only requests the masters its own targets use.
       Unrelated masters must not prevent a source from completing. *)
    masterProblems = Table[
      targets = DeleteDuplicates@Flatten[
        (#["MappingToRepresentative"]["MappedTargets"] &) /@
          Pick[members, groups, j], 1];
      IBPReductionProblemIR[{problem[[1]], "MasterConditions", j},
        Join[problem[[2]], <|"Targets" -> targets|>]],
      {j, Length[distinct]}];
    <|"Problem" -> problem, "MasterProblems" -> masterProblems,
      "Requirements" -> distinct,
      "Backend" -> prepared[[First[members]["InputIndex"], "Backend"]],
      "Execution" -> prepared[[First[members]["InputIndex"], "Execution"]]|>,
    {i, Length[classes]}];
  <|"Inputs" -> inputs, "Context" -> <|"Prepared" -> prepared, "Classes" -> classes,
    "InverseInvariantRules" -> invariants["InverseRules"]|>|>
];

(* Restrict an exact reduction to the requested targets. Every target that is
   already a master receives its identity rule. Keep precisely the masters
   used by these rules, so unrelated unsolved integrals do not block a source. *)
ibpReductionResultForProblem[problem_IBPReductionProblemIR, rules_List,
    masters_List, backend_Association] := Module[
  {index, selected, missing, used, validation, result},
  index = Association[rules];
  selected = Map[Function[target, target -> Lookup[index, target,
    If[MemberQ[masters, target], target, Missing["UnreducedTarget", target]]]],
    problem[[2, "Targets"]]];
  missing = Cases[selected, _Missing, Infinity];
  If[missing =!= {}, Return[Failure["IBPCollectionTargetMissing", <|"Targets" -> missing|>]]];
  used = DeleteDuplicates@Cases[Last /@ selected, _IBPIntegralIR, Infinity];
  used = Select[masters, MemberQ[used, #] &];
  validation = ibpValidateReductionRules[selected, used, problem];
  If[FailureQ[validation], Return[validation]];
  result = IBPReductionResultIR[
    StringRiffle[ToString /@ Flatten[{problem[[1]]}], "-"], <|
      "ProblemID" -> problem[[1]], "ProblemSignature" -> Hash[problem, "SHA256"],
      "Results" -> validation["Results"], "Masters" -> validation["Masters"],
      "Backend" -> backend|>];
  ValidateIBPReductionResultIR[result]
];

ibpReductionEvaluateFamily[input_Association] := Module[
  {problem = input["Problem"], job, reduction, groupReduction, results, failure},
  job = CompileKiraReductionJob[
    StringRiffle[ToString /@ Flatten[{problem[[1]]}], "-"], problem, input["Backend"]];
  If[FailureQ[job], Return[job]];
  reduction = RunKiraReduction[job];
  If[FailureQ[reduction], Return[reduction]];
  results = MapThread[Function[{masterProblem, requirements},
    groupReduction = ibpReductionResultForProblem[masterProblem,
      reduction[[2, "Results"]], reduction[[2, "Masters"]], reduction[[2, "Backend"]]];
    If[FailureQ[groupReduction], groupReduction,
      EvaluateIBPMasters[masterProblem, groupReduction, requirements, input["Execution"]]]
  ], {input["MasterProblems"], input["Requirements"]}];
  failure = SelectFirst[results, FailureQ, None];
  If[FailureQ[failure], failure, <|"Reduction" -> reduction, "MasterResults" -> results|>]
];

ibpReductionMapMasters[result_, problem_IBPReductionProblemIR,
    reduction_IBPReductionResultIR, member_Association, class_Association, inverseRules_List] := Module[
  {evaluations, mapped, integral, data, remaining, remainder},
  evaluations = If[ListQ[result], result, result[[2, "Evaluations"]]];
  mapped = Map[Function[evaluation, Module[{},
    integral = ibpFamilySourceBackMap[evaluation[[2, "Integral"]], member, class];
    If[!MemberQ[reduction[[2, "Masters"]], integral], Return[Nothing]];
    data = Map[ibpFamilySourceBackMap[#, member, class] /. inverseRules &,
      KeyTake[evaluation[[2]], {"Integral", "Expression", "Normalization",
        "KinematicConditions", "ConvergenceDomain", "AnalyticContinuation"}]];
    ValidateFamilyIntegralEvaluationIR[FamilyIntegralEvaluationIR[{problem[[1]], integral},
      Join[data, <|"ProblemID" -> problem[[1]], "ProblemSignature" -> Hash[problem, "SHA256"]|>]]]
  ]], evaluations];
  If[AnyTrue[mapped, FailureQ], Return[SelectFirst[mapped, FailureQ]]];
  remaining = Select[reduction[[2, "Masters"]],
    !MemberQ[ibpMasterEvaluationIntegral /@ mapped, #] &];
  If[remaining === {}, Return[ibpOrderMasterEvaluations[reduction[[2, "Masters"]], mapped]]];
  If[ListQ[result], Return[Failure["IBPCollectionMasterCoverageMismatch", <||>]]];
  remainder = IBPMasterEvaluationRemainderIR[{problem[[1]], "IBPMasterEvaluationRemainder"}, <|
    "Problem" -> problem, "Reduction" -> reduction, "Evaluations" -> mapped,
    "RemainingMasters" -> remaining, "Normalization" -> result[[2, "Normalization"]],
    "KinematicConditions" -> (ibpFamilySourceBackMap[
      result[[2, "KinematicConditions"]], member, class] /. inverseRules)|>];
  ValidateIBPMasterEvaluationRemainderIR[remainder]
];

ibpReductionAssembleCollection[context_Association, results_List] := Module[
  {prepared = context["Prepared"], classes = context["Classes"], reductions,
   masterResults, class, result, member, sourceIndex, problemIndex, problem,
   selected, rules, masters, reduction, mapped, remainder},
  reductions = ConstantArray[None, Length[#["Projection"][[2, "Problems"]]]] & /@ prepared;
  masterResults = reductions;
  Do[
    class = classes[[i]]; result = results[[i]];
    Do[
      member = class["Members"][[j]];
      sourceIndex = member["InputIndex"]; problemIndex = member["ProjectionProblemIndex"];
      problem = prepared[[sourceIndex, "Projection", 2, "Problems", problemIndex]];
      selected = KeyTake[Association[result["Reduction"][[2, "Results"]]],
        member["MappingToRepresentative"]["MappedTargets"]];
      rules = ibpFamilySourceBackMap[Normal[selected], member, class] /.
        context["InverseInvariantRules"][[sourceIndex]];
      masters = ibpFamilySourceBackMap[result["Reduction"][[2, "Masters"]], member, class];
      If[FailureQ[rules] || FailureQ[masters], Return[If[FailureQ[rules], rules, masters], Module]];
      reduction = ibpReductionResultForProblem[problem, rules, masters,
        result["Reduction"][[2, "Backend"]]];
      If[FailureQ[reduction], Return[reduction, Module]];
      mapped = ibpReductionMapMasters[
        result["MasterResults"][[class["RequirementIndices"][[j]]]], problem, reduction, member, class,
        context["InverseInvariantRules"][[sourceIndex]]];
      If[FailureQ[mapped], Return[mapped, Module]];
      reductions[[sourceIndex, problemIndex]] = reduction;
      masterResults[[sourceIndex, problemIndex]] = mapped,
      {j, Length[class["Members"]]}],
    {i, Length[classes]}];
  Table[
    If[!FreeQ[masterResults[[i]], _IBPMasterEvaluationRemainderIR, {1}],
      remainder = ibpSourceEvaluationRemainder[prepared[[i, "Projection"]],
        reductions[[i]], masterResults[[i]], prepared[[i, "Input"]]];
      If[FailureQ[remainder], remainder, IntegralReductionRemainder[remainder]],
      ibpFinishSourceEvaluation[prepared[[i, "Projection"]], reductions[[i]], masterResults[[i]],
        ibpSourceRemainingIntegralData[prepared[[i, "Input"]]]]],
    {i, Length[prepared]}]
];

(* Direct single-integral calls use exactly the same mathematical operations. *)
ibpReductionEvaluate[prepared_Association] := Module[{collection, results, assembled, failure},
  collection = ibpReductionPrepareCollection[{prepared}];
  If[FailureQ[collection], Return[collection]];
  results = ibpReductionEvaluateFamily /@ collection["Inputs"];
  failure = SelectFirst[results, FailureQ, None];
  If[FailureQ[failure], Return[failure]];
  assembled = ibpReductionAssembleCollection[collection["Context"], results];
  If[FailureQ[assembled], assembled, First[assembled]]
];
