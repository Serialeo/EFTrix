(* Explicit, typed composition of current integral transformations. The caller
   declares mathematical operations, not a physical-case name or an answer
   route. No search, fallback, backend execution, persistence or success label
   is added: success returns the actual final IR, failure retains its cause and
   the last valid representation in the current invocation. *)

ClearAll[integralReductionContract, integralReductionFailure,
  RunIntegralReduction];

integralReductionContract[operation_] := Switch[operation,
  BuildPhaseSpaceParameterization,
    {IntegralTaskIR, PhaseSpaceParameterizationIR, 1},
  BuildCoupledTransverseRepresentation,
    {IntegralTaskIR, CoupledTransverseRepresentationIR, 0},
  ReduceTransverseFourier,
    {PhaseSpaceParameterizationIR, TransverseFourierReductionIR, 0},
  ReduceRadialBessel,
    {TransverseFourierReductionIR, RadialBesselReductionIR, 0},
  BuildScalarEndpointParameterization,
    {RadialBesselReductionIR, ScalarEndpointParameterizationIR, 1},
  BuildEndpointDistributionExpansion,
    {ScalarEndpointParameterizationIR, EndpointDistributionExpansionIR, 0},
  CompleteEndpointDistributionExpansion,
    {EndpointDistributionExpansionIR, OrderedEndpointDistributionIR, 0},
  BuildIBPFamilyProjection,
    {IntegralTaskIR, IBPFamilyProjectionIR, 0},
  EvaluateOneLoopNullScaleIntegral,
    {IntegralTaskIR, AnalyticIntegralEvaluationIR, 0},
  EvaluateNullPlaneScalingIntegral,
    {IntegralTaskIR, AnalyticIntegralEvaluationIR, 0},
  _, Missing["UnsupportedIntegralTransformation"]
];

integralReductionFailure[tag_, task_, index_, operation_, cause_, current_, executed_] :=
  Failure[tag, <|"StepIndex" -> index, "Operation" -> operation,
    "Cause" -> cause, "LastValidResult" -> current,
    "ExecutedOperations" -> executed,
    "ContributionIdentity" -> task[[2, "ContributionIdentity"]]|>];

RunIntegralReduction[task_IntegralTaskIR, steps_List] := Module[
  {validation, expected = IntegralTaskIR, contracts = {}, contract,
   operation, arguments, current = task, result, executed = {}},
  validation = ValidateIntegralTaskIR[task];
  If[FailureQ[validation], Return[validation, Module]];
  If[steps === {}, Return[Failure["NonemptyIntegralReductionStepsRequired", <||>], Module]];
  (* Check the whole declared type/arity chain before performing a transform.
     Mathematical eligibility still belongs to each actual implementation.
     Return explicitly targets this Module, never merely its enclosing Do. *)
  Do[
    If[! MatchQ[steps[[i]], IntegralReductionStep[_Symbol, _List]],
      Return[integralReductionFailure["InvalidIntegralReductionStep", task,
        i, None, Failure["OperationSymbolAndArgumentListRequired", <||>], task, {}], Module]];
    operation = steps[[i, 1]];
    arguments = steps[[i, 2]];
    contract = integralReductionContract[operation];
    If[MissingQ[contract],
      Return[integralReductionFailure["UnsupportedIntegralReductionOperation", task,
        i, operation, Failure["ExplicitMathematicalTransformationRequired", <||>],
        task, {}], Module]];
    If[expected =!= contract[[1]] || Length[arguments] =!= contract[[3]],
      Return[integralReductionFailure["IntegralReductionStageContractMismatch", task,
        i, operation, Failure["InputHeadOrArgumentCountMismatch",
          <|"ExpectedInputHead" -> contract[[1]], "ActualInputHead" -> expected,
            "ExpectedArgumentCount" -> contract[[3]],
            "ActualArgumentCount" -> Length[arguments]|>], task, {}], Module]];
    AppendTo[contracts, contract];
    expected = contract[[2]],
    {i, Length[steps]}
  ];
  Do[
    operation = steps[[i, 1]];
    arguments = steps[[i, 2]];
    result = Apply[operation, Prepend[arguments, current]];
    If[FailureQ[result],
      Return[integralReductionFailure["IntegralReductionStageFailed", task,
        i, operation, result, current, executed], Module]];
    If[Head[result] =!= contracts[[i, 2]],
      Return[integralReductionFailure["IntegralReductionStageDidNotProduceIR", task,
        i, operation, Failure["UnexpectedTransformationResult",
          <|"Result" -> result|>], current, executed], Module]];
    current = result;
    AppendTo[executed, operation],
    {i, Length[steps]}
  ];
  current
];
RunIntegralReduction[task_, steps_] := Failure[
  "IntegralTaskAndExplicitReductionStepsRequired", <||>];
