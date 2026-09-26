(* The third-party parameterizer consumes the family itself. No matching
   against a hand-written list of evaluated one-loop integrals precedes it. *)
ClearAll[ibpSymbolicMasterCandidate, ibpSymbolicCutMasterCandidate];

(* The joint cone family is integrated before its auxiliary indices are
   specialized. A convergence domain derived from that original family is
   needed to restore the full supported distribution, including the vertex.
   An interior angular value alone does not supply this continuation. *)
ibpSymbolicCutMasterCandidate[problem_IBPReductionProblemIR, integral_IBPIntegralIR,
    requirements_Association, backend_WolframAnalyticBackend] := Module[
  {coordinates, input, domain, value, normalization, conditions, prefactor},
  coordinates = ibpPositiveCutCoordinates[problem, integral];
  If[coordinates === None, Return[None]];
  coordinates = Append[coordinates, "Conditions" ->
    (coordinates["Conditions"] && And @@ requirements["KinematicConditions"])];
  input = ibpPositiveCutIntegralData[coordinates, Lookup[backend[[2]], "Packages", <||>]];
  If[! AssociationQ[input] || ! KeyExistsQ[input, "ConvergenceDomain"], Return[None]];
  domain = input["ConvergenceDomain"];
  If[TrueQ[FullSimplify[Not[domain], Assumptions -> And @@ requirements["KinematicConditions"]]],
    Return[None]];
  conditions = Lookup[input, "ContinuationConditions", input["Conditions"]];
  prefactor = If[input["Operation"] === "FeynmanIntegral", input["Prefactor"], 1];
  input = KeyDrop[input, {"Support", "ConvergenceDomain"}];
  value = wolframAnalyticRun[input, backend];
  If[value === None || FailureQ[value], Return[value]];
  If[Head[value] === ConditionalExpression,
    If[! TrueQ[FullSimplify[value[[2]],
        Assumptions -> conditions]], Return[None]];
    value = value[[1]]];
  normalization = If[requirements["Normalization"] === "MinkowskiDMeasure", 1,
    (I Pi^(problem[[2, "Dimension"]]/2))^-Length[problem[[2, "LoopMomenta"]]]];
  ValidateFamilyIntegralEvaluationIR[FamilyIntegralEvaluationIR[{problem[[1]], integral}, <|
    "ProblemID" -> problem[[1]], "ProblemSignature" -> Hash[problem, "SHA256"],
    "Integral" -> integral,
    "Expression" -> IRProduct[{IRScalar[normalization prefactor value], coordinates["Support"]}],
    "Normalization" -> requirements["Normalization"],
    "KinematicConditions" -> requirements["KinematicConditions"],
    "ConvergenceDomain" -> domain,
    "AnalyticContinuation" ->
      "JointMeromorphicContinuationOfTheDimensionallyDefinedFutureConeConvolutionWithPrincipalUncutPowers"|>]]
];

ibpSymbolicMasterCandidate[problem_IBPReductionProblemIR, integral_IBPIntegralIR,
    requirements_Association, execution_Association] := Module[
  {data = problem[[2]], backend, powers, value, normalization},
  backend = Lookup[execution, "AnalyticBackend", None];
  If[backend === None, Return[None]];
  (* GFAD describes causal ordinary denominators, not positive-energy cuts.
     Passing a cut as GFAD would change the mathematical input. *)
  If[AnyTrue[data["Cut"], # =!= 0 &],
    Return[ibpSymbolicCutMasterCandidate[problem, integral, requirements, backend]]];
  If[! KeyExistsQ[Lookup[backend[[2]], "Packages", <||>], "FeynCalc"], Return[None]];
  powers = ibpIntegralEffectivePowers[integral, data];
  If[! AllTrue[Pick[data["Prescription"], # =!= 0 & /@ powers], MemberQ[{-1, 1}, #] &] ||
      Length[DeleteDuplicates[Pick[data["Prescription"], # =!= 0 & /@ powers]]] > 1,
    Return[None]];
  value = wolframAnalyticRun[<|"Operation" -> "FeynmanIntegral",
    "Propagators" -> data["Propagators"], "Powers" -> powers,
    "LoopMomenta" -> data["LoopMomenta"], "ExternalMomenta" -> data["ExternalMomenta"],
    "ScalarProducts" -> data["ScalarProducts"], "Dimension" -> data["Dimension"],
    "Prescription" -> data["Prescription"],
    "Conditions" -> And @@ requirements["KinematicConditions"]|>, backend];
  If[value === None || FailureQ[value], Return[value]];
  normalization = If[requirements["Normalization"] === "MinkowskiDMeasure", 1,
    (I Pi^(data["Dimension"]/2))^-Length[data["LoopMomenta"]]];
  ValidateFamilyIntegralEvaluationIR[FamilyIntegralEvaluationIR[{problem[[1]], integral}, <|
    "ProblemID" -> problem[[1]], "ProblemSignature" -> Hash[problem, "SHA256"],
    "Integral" -> integral, "Expression" -> normalization value,
    "Normalization" -> requirements["Normalization"],
    "KinematicConditions" -> requirements["KinematicConditions"],
    "ConvergenceDomain" -> True,
    "AnalyticContinuation" -> "FeynmanPrescriptionFromConvergentParameterIntegral"|>]]
];

ibpDefineMasterEvaluator["Symbolic", <|"Priority" -> 0, "Evaluate" -> ibpSymbolicMasterCandidate|>];
