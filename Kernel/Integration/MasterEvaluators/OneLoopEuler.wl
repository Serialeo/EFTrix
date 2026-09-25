(* Automatic admission adapter for the exact one-loop Euler evaluator. The
   public evaluator keeps its diagnostic Failure contract; this candidate maps
   only confirmed mathematical form mismatches to None so wider capabilities
   remain reachable. *)

ClearAll[
  ibpOneLoopEulerQuadraticInapplicableCauseQ,
  ibpOneLoopEulerInapplicableFailureQ,
  ibpOneLoopEulerMasterCandidate
];

ibpOneLoopEulerQuadraticInapplicableCauseQ[
  Failure[tag_, _Association]
] := MemberQ[
  {
    "ProjectedQuadraticLoopDegreeRequired",
    "PositiveProjectedQuadraticNormalizationRequired",
    "ProjectedQuadraticShiftUnsupported",
    "ProjectedQuadraticMassUnsupported"
  },
  tag
];

ibpOneLoopEulerQuadraticInapplicableCauseQ[_] := False;

ibpOneLoopEulerInapplicableFailureQ[
  Failure["EulerQuadraticReconstructionRequired", data_Association]
] := Module[{causes = Lookup[data, "Causes", {}]},
  ListQ[causes] && causes =!= {} &&
    AllTrue[causes, ibpOneLoopEulerQuadraticInapplicableCauseQ]
];

ibpOneLoopEulerInapplicableFailureQ[Failure[tag_, _Association]] := MemberQ[
  {
    "UnqualifiedEulerFamily",
    "OneLoopIndependentExternalMomentaRequired",
    "EulerFamilyMismatchOrNumeratorUnsupported",
    "EulerOneOrTwoActiveDenominatorsRequired",
    "EulerUncutFeynmanPrescriptionRequired",
    "EulerAssumptionsMustBeKinematic",
    "EulerLoopDependentDenominatorsRequired",
    "EulerExternalInvariantUnresolved",
    "EulerEndpointMonomialNotAvailable",
    "PositiveEulerPolynomialDomainUnavailable",
    "EulerPoleOrNonExactValueRequiresSymbolicLimit"
  },
  tag
];

ibpOneLoopEulerInapplicableFailureQ[_] := False;

ibpOneLoopEulerMasterCandidate[
  problem_IBPReductionProblemIR,
  integral_IBPIntegralIR,
  requirements_Association
] := Module[{result},
  result = EvaluateOneLoopEulerIntegral[
    problem,
    integral,
    <|
      "Normalization" -> requirements["Normalization"],
      "KinematicAssumptions" -> requirements["KinematicConditions"]
    |>
  ];
  If[ibpOneLoopEulerInapplicableFailureQ[result], None, result]
];

ibpDefineMasterEvaluator[
  "OneLoopEuler",
  <|"Priority" -> 10, "Evaluate" -> ibpOneLoopEulerMasterCandidate|>
];
